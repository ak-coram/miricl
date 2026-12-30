import {setup} from '../client.mjs';
import {config, examples} from './examples.mjs';
import {elisp} from './syntax.mjs';

setup(config, examples, elisp, {debuggerOptions: {preferredLanguage: 'elisp',
  onFrame(frame) {
    const language = !frame || frame.language === 'elisp' ? 'Emacs Lisp' : 'Common Lisp';
    document.querySelector('label[for="debug-expression"]').textContent =
      language + ' expression in the selected frame';
    document.querySelector('label[for="debug-arguments"]').textContent =
      'Restart arguments (optional ' + language + ' list expression)';
    document.getElementById('debug-arguments').placeholder = '(list replacement-value)';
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
document.getElementById('mode').value = config.defaultMode;
await import('../app.mjs');
