import {EditorView} from 'codemirror';
import {WorksheetInput} from './input.mjs';

// Keep the application's own syntax and evaluator. No language server
// or Lisp-specific input rules are needed for basic editing.
class PlainInput extends WorksheetInput {
  extensions() {
    return EditorView.theme({
      '&': {backgroundColor: '#fffff4', border: '1px solid #777', height: '8em',
        minHeight: '4em', overflow: 'hidden', resize: 'vertical'},
      '.cm-scroller': {fontFamily: 'inherit', lineHeight: '1.65', overflow: 'auto'},
      '.cm-content': {padding: '8px 6px'},
      '.cm-matchingBracket': {backgroundColor: '#ccffff'},
    });
  }
}
customElements.define('worksheet-input', PlainInput);
