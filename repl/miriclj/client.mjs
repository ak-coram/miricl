import {clojure} from '@codemirror/legacy-modes/mode/clojure';
import {setup} from '../client.mjs';
import {config, examples} from './examples.mjs';

setup(config, examples, clojure, {debuggerOptions: {preferredLanguage: 'clojure',
  onFrame(frame) {
    const clojure = !frame || frame.language === 'clojure';
    document.querySelector('label[for="debug-expression"]').textContent =
      `${clojure ? 'Clojure' : 'Common Lisp'} expression in the selected frame`;
    document.querySelector('label[for="debug-arguments"]').textContent = clojure
      ? 'Restart arguments (optional Clojure vector)' : 'Restart arguments (optional Common Lisp list expression)';
    document.getElementById('debug-arguments').placeholder = clojure ? '[replacement-value]' : '(list replacement-value)';
  },
}});
document.getElementById('debug-expression').onkeydown = event => {
  if (!event.isComposing && event.key === 'Enter' && (event.ctrlKey || event.metaKey)) {
    event.preventDefault();
    document.getElementById('debug-evaluate').click();
  }
};
const mode = new URLSearchParams(location.search).get('mode');
if (config.modes.includes(mode)) config.defaultMode = mode;
await import('../app.mjs');
