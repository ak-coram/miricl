// Bundle against the adapter from the exact base image. Each VM owns its
// callbacks, terminal input and in-flight request.
import {Miricl} from 'miricl:adapter';
import {runProcess, startProcess, startNetwork, processEnvironment} from './process.mjs';
export {Miricl, MiriclError} from 'miricl:adapter';

const instantiate = Miricl.instantiate.bind(Miricl);
const quoted = text => '"' + text.replace(/["\\]/gu, '\\$&') + '"';
const flag = value => value ? 't' : 'nil';
const position = (n, min) => Number.isInteger(n) && n >= min && n < 2 ** 30;
Miricl.instantiate = async (image, {dev, imports, processDirectory, ...options} = {}) => {
  if (options.moduleRegistry?.has('miriel')) throw Error('Conflicting JavaScript module miriel');
  let active, lookup, complete, pending = '', sequence = 0;
  // Only a connected Node editor has a process directory mapper.
  // A detached editor must not inherit standalone miriel's working directory.
  const directory = processDirectory ?? (imports?.mirimacs ? false : options.moduleDirectory ?? '.');
  const requests = new Set();
  let onReady, scheduled = false, localPending = false;
  function ready(wake) {
    if (vm.closed) return;
    wake?.();
    if (!onReady || scheduled) return;
    scheduled = true;
    queueMicrotask(() => {
      scheduled = false;
      if (!vm.closed && onReady && (localPending || [...requests].some(handle => handle.pending()))) {
        localPending = false;
        onReady();
      }
    });
  }
  const miriel = {
    // In-image pipes have no host request handle to poll. Defer the
    // display wakeup until the editor is attached and the VM has yielded.
    processReady() {localPending = true; ready();},
    processEnvironment: () => processEnvironment(directory),
    runProcess: (...args) => runProcess(directory, ...args),
    startProcess(...args) {
      if (!vm.threads) throw Error('Asynchronous subprocesses require a scheduler.');
      return startProcess(directory, requests, ready, ...args);
    },
    startNetwork(...args) {
      if (!vm.threads) throw Error('Network processes require a scheduler.');
      return startNetwork(directory, requests, ready, ...args);
    },
    source: () => active.source, file: () => active.file,
    lookup(fn) {lookup = fn;},
    complete(fn) {complete = fn;},
    value(text) {active.value = text;},
    state(name) {active.state = name;},
  };
  const vm = await instantiate(image, {...options, imports: {...imports, miriel}});
  try {
    vm.threads?.providers.add({requests, close() {for (const handle of requests) handle.dispose();}});
    // Startup forms can have launched children before the display attaches.
    Object.defineProperty(vm, 'onProcessReady', {
      get() {return onReady;},
      set(fn) {onReady = fn; ready();},
    });
    await vm.evaluateAsync('(miriel::initialize-session)', {eof: true});
    vm.elispCompletions = prefix => {
      if (typeof prefix !== 'string') throw TypeError('Expected an Elisp name prefix.');
      return complete(prefix);
    };
    vm.elispFunction = name => {
      if (typeof name !== 'string') throw TypeError('Expected an Elisp function name.');
      const fn = lookup(name);
      if (typeof fn !== 'function') throw ReferenceError('Unknown Elisp function: ' + name);
      return fn;
    };
    async function evaluate(source, {mode = 'native', file = '<repl>', lexical, revision, load = false,
        start = 0, line = 1, column = 1, step = false, requestId = ++sequence} = {},
        terminal = false, eof = true, enqueue) {
      if (active) throw Error('An Elisp evaluation is already in progress.');
      if (typeof source !== 'string' || typeof file !== 'string') throw TypeError('Expected Elisp source and filename.');
      if (mode !== 'native' && mode !== 'hir') throw RangeError('Expected hir or native mode.');
      if (lexical !== undefined && typeof lexical !== 'boolean') throw TypeError('Expected a boolean lexical option.');
      if (!position(start, 0) || !position(line, 1) || !position(column, 1) ||
          !(revision === undefined || position(revision, 0) || (typeof revision === 'string' && [...revision].length <= 128)))
        throw RangeError('Invalid Elisp source position or revision.');
      if (step && (mode !== 'hir' || !options.onDebugger)) throw Error('Stepping requires the interactive HIR debugger.');
      const dialect = lexical !== undefined ? flag(lexical) :
        !load && (file === '<repl>' || file === 'repl.el') ? ':repl' : ':file';
      const version = typeof revision === 'string' ? quoted(revision) : revision ?? 'nil';
      const args = [':' + mode, dialect, version, start, line, column, flag(step), flag(terminal), flag(eof), flag(load)];
      const entry = '(miriel::submit ' + args.join(' ') + ')';
      active = {source, file};
      try {
        const result = await (enqueue ? enqueue(entry, {eof: true}) : vm.evaluateAsync(entry, {eof: true}));
        const {value, state} = active;
        return {...result, value, requestId, incomplete: state === 'incomplete', aborted: state === 'aborted'};
      } finally {active = undefined;}
    }
    vm.evaluateElisp = (source, options) => evaluate(source, options);
    async function input(line, first, eof, enqueue) {
      const source = (first ? '' : pending) + line;
      pending = '';
      const result = await evaluate(source, {mode: vm.terminal.mode}, true, eof, enqueue);
      if (result.incomplete) pending = source + '\n';
      const text = result.value === undefined ? '' : result.value + '\n';
      return {...result, output: result.output + text};
    }
    vm.terminal = {
      mode: 'native',
      start() {pending = ''; return {output: ''};},
      readLine: (line, first = false, enqueue) => input(line, first, false, enqueue),
      end: () => pending ? input('', false, true) : {output: ''},
    };
    if (dev) await vm.connectDevelopment({...dev, readLine: vm.terminal.readLine});
    return vm;
  } catch (error) {vm.close(); throw error;}
};
