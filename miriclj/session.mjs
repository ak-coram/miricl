// Browser and Node restore the initialized language, then bind this session's imports.
import {loadMiricl} from './miricl-loader.mjs';
const string = text => '"' + text.replace(/["\\]/gu, '\\$&') + '"';

export async function createSession(readAsset, {progress = () => {}, onOutput, onDebugger, development = false, onNamespace} = {}) {
  progress('Loading miriclj');
  const [image, bridge] = await Promise.all(['miriclj-image.wasm.gz', 'session.lisp'].map(readAsset));
  let value, namespace, busy = false;
  const vm = await loadMiricl(image, {onOutput, onDebugger, imports: {miriclj: {
    value(text) {value = text;}, namespace(text) {if (text !== namespace) onNamespace?.(text); namespace = text;},
  }}});
  const evaluate = source => vm.evaluateAsync(source, {eof: true});
  try {
    vm.mountFile('/session.lisp', bridge);
    await evaluate('(progn (load "/session.lisp") (values))');
    await evaluate('(progn (miriclj::publish-repl-namespace miriclj::*current-namespace*) (values))');
    if (development) {
      vm.mountFile('/wasi-repl.lisp', await readAsset('wasi-repl.lisp'));
      await evaluate('(progn (load "/wasi-repl.lisp") (values))');
      await vm.connectDevelopment({
        ...development,
        readLine(line, first) {
          return evaluate(`(progn ${first ? '(miriclj::reset-terminal-input)' : ''}
            (miriclj::wasi-repl-line ${string(line)} 1048576)
            (miriclj::publish-repl-namespace miriclj::*current-namespace*) (values))`);
        }
      });
    }
    return {
      vm,
      get namespace() {return namespace;},
      async evaluate(source, {mode, file = 'repl.clj', step = false} = {}) {
        if (typeof source !== 'string' || typeof file !== 'string') throw new TypeError('Expected Clojure source text and filename.');
        if (mode !== undefined && mode !== 'hir' && mode !== 'native') throw new Error('Unknown evaluation mode.');
        if (step && (mode !== 'hir' || !onDebugger)) throw new Error('Stepping requires the interactive HIR debugger.');
        if (busy) throw new Error('An evaluation is already in progress.');
        busy = true;
        value = undefined;
        try {
          const evaluationMode = mode === undefined ? '(miriclj::default-evaluation-mode)' : ':' + mode;
          const result = await evaluate(`(miriclj::submit-repl-source ${string(source)} ${evaluationMode} ${string(file)} ${step ? 't' : 'nil'})`);
          return {...result, value, namespace, aborted: value === undefined};
        } finally {busy = false;}
      },
      close: () => vm.close(),
    };
  } catch (error) {vm.close(); throw error;}
}
