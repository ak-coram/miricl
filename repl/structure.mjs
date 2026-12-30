import {isolateHistory} from '@codemirror/commands';
import {foldCode, foldedRanges, foldGutter, foldService, unfoldCode, unfoldEffect} from '@codemirror/language';
import {LSPPlugin} from '@codemirror/lsp-client';
import {EditorSelection, Prec, StateEffect, StateField} from '@codemirror/state';
import {keymap, ViewPlugin} from '@codemirror/view';

// CodeMirror queries folds synchronously, one visible line at a time.
// Cache only the ranges returned for the exact document on screen.
const setFolds = StateEffect.define();
const folds = StateField.define({
  create: () => new Map(),
  update(value, transaction) {
    if (transaction.docChanged) return new Map();
    return transaction.effects.find(effect => effect.is(setFolds))?.value ?? value;
  },
  provide: field => foldService.of((state, start) => state.field(field).get(start) ?? null),
});

const folding = ViewPlugin.define(view => {
  let timer, pending;
  async function refresh() {
    const plugin = LSPPlugin.get(view);
    if (!plugin) return;
    const {client, uri} = plugin, {doc} = view.state;
    const params = {textDocument: {uri}};
    pending = {client, params};
    const current = () => pending?.params === params && view.state.doc === doc;
    try {
      client.sync();
      const result = await client.request('textDocument/foldingRange', params);
      if (!current()) return;
      const ranges = new Map();
      for (const {startLine, startCharacter, endLine, endCharacter} of result ?? []) {
        const first = doc.line(startLine + 1), last = doc.line(endLine + 1);
        const from = first.from + (startCharacter ?? first.length);
        const to = last.from + (endCharacter ?? last.length);
        if (from >= first.from && from <= first.to && to > first.to && to <= last.to)
          ranges.set(first.from, {from, to});
      }
      // CodeMirror maps folded text through edits, including edits that
      // remove an opener outside the hidden text. Retire obsolete folds.
      const effects = [setFolds.of(ranges)];
      foldedRanges(view.state).between(0, doc.length, (from, to) => {
        const range = ranges.get(doc.lineAt(from).from);
        if (range?.from !== from || range.to !== to) effects.push(unfoldEffect.of({from, to}));
      });
      view.dispatch({effects});
    } catch {
      // Automatic requests can time out while the worker is evaluating.
      // Leave the editor usable and try again on the next change.
    } finally {
      if (current()) pending = null;
    }
  }
  function cancel() {
    clearTimeout(timer);
    pending?.client.cancelRequest(pending.params);
    pending = null;
  }
  function schedule() {
    cancel();
    if (view.state.doc.lines > 1) timer = setTimeout(refresh, 200);
  }
  schedule();
  return {update(update) {if (update.docChanged) schedule();}, destroy: cancel};
});

const expanding = new WeakMap();

async function expand(view) {
  const plugin = LSPPlugin.get(view);
  if (!plugin) return;
  const {client, uri} = plugin, {doc} = view.state;
  let {selection} = view.state;
  // Repeated presses can arrive before the first reply. That one
  // reply already contains the entire chain of enclosing forms.
  const pending = expanding.get(plugin);
  if (pending?.current()) {pending.count++; return;}
  if (pending) client.cancelRequest(pending.params);
  const request = {
    count: 1,
    params: {textDocument: {uri}, positions: selection.ranges.map(range => plugin.toPosition(range.from))},
    current: () => expanding.get(plugin) === request && plugin === LSPPlugin.get(view) &&
      view.state.doc === doc && view.state.selection.eq(selection),
  };
  expanding.set(plugin, request);
  try {
    client.sync();
    const result = await client.request('textDocument/selectionRange', request.params);
    if (!request.current() || !result) return;
    let ranges = selection.ranges;
    const main = selection.mainIndex;
    while (request.count-- > 0) {
      ranges = ranges.map((range, i) => {
        while (result[i]) {
          const item = result[i];
          result[i] = item.parent;
          const from = plugin.fromPosition(item.range.start), to = plugin.fromPosition(item.range.end);
          if (from <= range.from && range.to <= to && (from < range.from || range.to < to))
            return range.anchor > range.head ? EditorSelection.range(to, from) : EditorSelection.range(from, to);
        }
        return range;
      });
      // Keep rapid expansions separate so undoSelection shrinks by one form.
      const expanded = EditorSelection.create(ranges, main);
      if (expanded.eq(selection)) break;
      selection = expanded;
      view.dispatch({selection, scrollIntoView: true,
        annotations: isolateHistory.of('full'), userEvent: 'select.structure'});
    }
  } catch (error) {
    if (request.current()) plugin.reportError('Expand selection failed', error);
  } finally {
    if (expanding.get(plugin) === request) expanding.delete(plugin);
  }
}

export const structure = {
  clientCapabilities: {textDocument: {foldingRange: {lineFoldingOnly: false}, selectionRange: {}}},
  editorExtension: [
    folds, folding, foldGutter({foldingChanged: update => update.startState.field(folds) !== update.state.field(folds)}),
    Prec.high(keymap.of([
      {key: 'Mod-i', run(view) {expand(view); return true;}},
      {key: 'Ctrl-Shift-[', mac: 'Cmd-Alt-[', run: foldCode},
      {key: 'Ctrl-Shift-]', mac: 'Cmd-Alt-]', run: unfoldCode},
    ])),
  ],
};
