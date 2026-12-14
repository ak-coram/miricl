// Appended to the matching runtime adapter inside the miriclj image. Keep
// evaluator state and host callbacks private to each restored instance.
{
  const instantiate = Miricl.instantiate.bind(Miricl);
  const quote = text => '"' + text.replace(/["\\]/gu, '\\$&') + '"';

  Miricl.instantiate = async (image, {dev, onNamespace, imports, ...options} = {}) => {
    let value, namespace, lookup, busy = false;
    const miriclj = {
      ...imports?.miriclj,
      value(text) {value = text;},
      lookup(fn) {lookup = fn;},
      namespace(text) {
        if (text !== namespace) onNamespace?.(text);
        namespace = text;
      }
    };
    const vm = await instantiate(image, {...options, imports: {...imports, miriclj}});
    const evaluate = source => vm.evaluateAsync(source, {eof: true});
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
      vm.evaluateClojure = async (source, {mode, file = 'repl.clj', step = false} = {}) => {
        if (typeof source !== 'string' || typeof file !== 'string') throw new TypeError('Expected Clojure source text and filename.');
        if (mode !== undefined && mode !== 'hir' && mode !== 'native') throw new Error('Unknown evaluation mode.');
        if (step && (mode !== 'hir' || !options.onDebugger)) throw new Error('Stepping requires the interactive HIR debugger.');
        if (busy) throw new Error('An evaluation is already in progress.');
        busy = true;
        value = undefined;
        try {
          const evaluationMode = mode === undefined ? '(miriclj::default-evaluation-mode)' : ':' + mode;
          const result = await evaluate(`(miriclj::submit-repl-source ${quote(source)} ${evaluationMode} ${quote(file)} ${step ? 't' : 'nil'})`);
          return {...result, value, namespace, aborted: value === undefined};
        } finally {busy = false;}
      };
      vm.terminal = {
        start: () => evaluate('(miriclj::wasi-repl-start)'),
        readLine: (line, first = false) => evaluate(`(miriclj::submit-repl-line ${quote(line)} ${first ? 't' : 'nil'})`),
        end: () => evaluate('(miriclj::wasi-repl-eof)')
      };
      if (dev) await vm.connectDevelopment({...dev, readLine: vm.terminal.readLine});
      return vm;
    } catch (error) {vm.close(); throw error;}
  };
}
