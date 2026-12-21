import {EditorView, minimalSetup} from 'codemirror';
import {emacsStyleKeymap} from '@codemirror/commands';
import {keymap} from '@codemirror/view';
import {bracketMatching} from '@codemirror/language';

// The same document and UTF-16 selection serve the editor, transcript,
// debugger links, history and evaluate-selection command.
export class WorksheetInput extends HTMLElement {
  extensions() {return [];}
  connectedCallback() {
    if (this.view) return;
    const doc = this.textContent;
    this.replaceChildren();
    this.view = new EditorView({parent: this, doc, extensions: [
      keymap.of(emacsStyleKeymap), minimalSetup,
      bracketMatching(),
      EditorView.lineWrapping,
      EditorView.contentAttributes.of({'aria-labelledby': 'source-label', 'aria-multiline': 'true',
        spellcheck: 'false', autocapitalize: 'off', autocomplete: 'off'}),
      EditorView.updateListener.of(update => {
        if (update.docChanged) this.dispatchEvent(new Event('input'));
      }),
      this.extensions(),
    ]});
  }
  get value() {return this.view.state.doc.toString();}
  set value(text) {
    const insert = this.view.state.toText(text);
    this.view.dispatch({changes: {from: 0, to: this.view.state.doc.length, insert},
      selection: {anchor: insert.length}, scrollIntoView: true});
  }
  get selectionStart() {return this.view.state.selection.main.from;}
  get selectionEnd() {return this.view.state.selection.main.to;}
  setSelectionRange(anchor, head) {
    this.view.dispatch({selection: {anchor, head}, scrollIntoView: true});
  }
  focus() {this.view.focus();}
}
