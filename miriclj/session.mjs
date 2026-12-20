// The build resolves this module to the matching adapter inside the image.
import {Miricl} from 'miricl:adapter';
export {Miricl, MiriclError} from 'miricl:adapter';

// Keep evaluator state and host callbacks private to each restored instance.
{
  const instantiate = Miricl.instantiate.bind(Miricl);
  const quote = text => '"' + text.replace(/["\\]/gu, '\\$&') + '"';

  Miricl.instantiate = async (image, {dev, onNamespace, imports, ...options} = {}) => {
    // The language adapter adds this host import after the loader has
    // checked the imports supplied by the embedding application.
    if (options.moduleRegistry?.has('miriclj')) throw new Error('Conflicting JavaScript module miriclj');
    let value, namespace, lookup, busy = false, sequence = 0, lastStop, pendingInput;
    let pending = '', trace = '', allFrames = '';
    const miriclj = {
      ...imports?.miriclj,
      input() {
        const text = pendingInput;
        if (typeof text !== 'string') throw new Error('No pending Clojure input.');
        pendingInput = undefined;
        return text;
      },
      value(text) {value = text;},
      lookup(fn) {lookup = fn;},
      pending() {return pending;},
      savePending(text) {pending = text;},
      trace(details) {return details ? allFrames : trace;},
      saveTrace(language, all) {trace = language; allFrames = all;},
      namespace(text) {
        if (text !== namespace) onNamespace?.(text);
        namespace = text;
      }
    };
    const onDebugger = options.onDebugger && (event => {
      if (busy && event.type === 'stopped' && !event.stop.parentSessionId) {
        const {diagnostic, backtrace} = event.stop;
        if (diagnostic) lastStop = {diagnostic, backtrace};
      }
      return options.onDebugger(event);
    });
    const vm = await instantiate(image, {...options, onDebugger, imports: {...imports, miriclj}});
    const evaluate = source => vm.evaluateAsync(source, {eof: true});
    async function submit(text, wrapper, terminal = false, enqueue) {
      // CL history stores the wrapper. Pass the original input once through
      // this instance's adapter, so a saved image cannot retain it there.
      if (busy) throw new Error('An evaluation is already in progress.');
      if (typeof text !== 'string') throw new TypeError('Expected Clojure source text.');
      busy = true;
      pendingInput = text;
      value = lastStop = undefined;
      try {
        const result = await (enqueue ? enqueue(wrapper, {eof: true}) : evaluate(wrapper));
        if (terminal) return result;
        const aborted = !result.quit && value === undefined;
        return {...result, ...(aborted && lastStop), value, namespace, aborted};
      } finally {busy = false; lastStop = pendingInput = undefined;}
    }
    try {
      await evaluate('(miriclj::initialize-session)');
      vm.clojureFunction = name => {
        if (typeof name !== 'string' || name.indexOf('/') < 1 || name.indexOf('/') === name.length - 1)
          throw new TypeError('Expected a qualified Clojure function name such as user/greet.');
        const fn = lookup(name);
        if (fn === undefined) throw new ReferenceError(`Unknown Clojure Var ${name}.`);
        if (fn === null) throw new TypeError(`Clojure Var ${name} is not a function.`);
        return fn;
      };
      Object.defineProperty(vm, 'clojureNamespace', {get: () => namespace});
      vm.evaluateClojure = async (source, {mode, file = 'repl.clj', step = false, revision,
        start = 0, line = 1, column = 1, requestId = ++sequence} = {}) => {
        if (typeof source !== 'string' || typeof file !== 'string') throw new TypeError('Expected Clojure source text and filename.');
        if (mode !== undefined && mode !== 'hir' && mode !== 'native') throw new Error('Unknown evaluation mode.');
        if (step && (mode !== 'hir' || !options.onDebugger)) throw new Error('Stepping requires the interactive HIR debugger.');
        const position = (n, min) => Number.isInteger(n) && n >= min && n < 2 ** 30;
        if (!position(start, 0) || !position(line, 1) || !position(column, 1) ||
            !(revision === undefined || position(revision, 0) ||
              (typeof revision === 'string' && revision.length <= 256 && [...revision].length <= 128)))
          throw new TypeError('Invalid Clojure source position or revision.');
        try {
          const evaluationMode = mode === undefined ? '(miriclj::default-evaluation-mode)' : ':' + mode;
          const version = typeof revision === 'string' ? quote(revision) : revision ?? 'nil';
          const result = await submit(source, `(miriclj::submit-repl-source ${evaluationMode} ${quote(file)} ${step ? 't' : 'nil'} ${version} ${start} ${line} ${column})`);
          return {...result, requestId};
        } catch (error) {
          error.namespace = namespace;
          error.requestId = requestId;
          throw error;
        }
      };
      vm.terminal = {
        start: () => submit('', '(miriclj::submit-repl-line :start)', true),
        readLine: (line, first = false, enqueue) => submit(line, first ? '(miriclj::submit-repl-line :first)' :
          '(miriclj::submit-repl-line :line)', true, enqueue),
        end: () => submit('', '(miriclj::submit-repl-line :end)', true)
      };
      if (dev) await vm.connectDevelopment({...dev, readLine: vm.terminal.readLine});
      return vm;
    } catch (error) {vm.close(); throw error;}
  };
}
