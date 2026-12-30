import {commonLisp as mode} from '@codemirror/legacy-modes/mode/commonlisp';
import {setup} from '../client.mjs';
import {worksheetInspector} from '../repl-inspector.mjs';
import {config, examples} from './examples.mjs';

// Keep Enter synchronous, including during startup and while evaluating.
// The stream mode normally aligns LET bodies under the binding list.
const commonLisp = {
  ...mode,
  token(stream, state) {
    const head = state.lastType === 'open';
    const style = mode.token(stream, state);
    if (head && state.lastType === 'symbol' && /^(?:(?:cl|common-lisp)::?)?let\*?$/iu.test(stream.current()))
      state.ctx.indentTo = state.ctx.start + stream.indentUnit;
    return style;
  },
};

setup(config, examples, commonLisp, {inspector: worksheetInspector,
  debuggerOptions: {inspectLocals: true}});
await import('../app.mjs');
