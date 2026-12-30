export const config = {
  name: 'miriel', language: 'elisp', storageKey: 'miricl.miriel.sessions.v1',
  modes: ['native', 'hir', 'step'], defaultMode: 'native',
  modeLabels: {native: 'Native', hir: 'HIR', step: 'Step in HIR'},
  defaultFile: 'repl.el', allowSelection: true, inputHistory: true, backgroundOutput: true,
  busyStatus: 'Evaluating…', rejectedMessage: 'Evaluation failed.', cancelledMessage: 'Evaluation cancelled.',
  manualBase: 'https://www.gnu.org/software/emacs/manual/html_node/elisp/',
  // Selections can start far below the cookie. Store the dialect with
  // the transcript entry so sharing and replay cannot change it.
  selectionOptions(source) {
    const lines = source.split(/\r?\n/u, 2), first = lines[0].startsWith('#!') ? lines[1] : lines[0];
    const cookie = first?.startsWith(';') && first.split('-*-')[1];
    const dialect = cookie && /(?:^|;)\s*lexical-binding\s*:\s*([^;]*)/u.exec(cookie);
    return {lexical: dialect?.[1]?.trim() !== 'nil'};
  },
  evaluationOptions({mode, lexical}, replay) {
    return {lexical, mode: mode === 'step' ? 'hir' : mode, step: !replay && mode === 'step'};
  },
};

export const examples = [
  {group: 'Getting started', id: 'triangles', file: 'examples/triangles.el', category: 'Functions',
    title: 'Count seats in a theater', manual: 'Defining-Functions.html',
    note: 'Change the number of rows. The last row has one more seat than the row before it.'},
  {group: 'Getting started', id: 'scope', file: 'examples/scope.el', category: 'Binding',
    title: 'Compare lexical and dynamic scope', manual: 'Selecting-Lisp-Dialect.html',
    note: 'Evaluate the file, change the first line from t to nil, then run it again. Which x does the closure update?'},
  {group: 'Getting started', id: 'macro', file: 'examples/macro.el', category: 'Macros',
    title: 'Evaluate a report when it is due', manual: 'Defining-Macros.html',
    note: 'The macro splices both forms into its body with ,@. Set due to nil. Which message disappears?'},
  {group: 'Emacs Lisp idioms', id: 'symbols', file: 'examples/symbols.el', category: 'Symbol cells',
    title: 'Set a temporary fare', manual: 'Symbol-Components.html',
    note: 'Try F12 on fare in (fare 4), then on the bare variable. Why does the discount change the price for just one call?'},
  {group: 'Emacs Lisp idioms', id: 'obarray', file: 'examples/obarray.el', category: 'Interning',
    title: 'Count visits in a private guest book', manual: 'Creating-Symbols.html',
    note: 'Ada makes two visits. Her private symbol stores the count in its property list. Compare it with the symbol read from the program.'},
  {group: 'Emacs Lisp idioms', id: 'hooks', file: 'examples/hooks.el', category: 'Hooks',
    title: 'Format a preview title', manual: 'Running-Hooks.html',
    note: 'Swap the two functions in preview-hook and run again. Both closures edit the same title. What happens to the prefix?'},
  {group: 'Emacs Lisp idioms', id: 'loop', file: 'examples/loop.el', category: 'cl-lib',
    title: 'Collect the consonants', manual: 'https://www.gnu.org/software/emacs/manual/html_node/cl/Loop-Examples.html',
    note: 'Emacs Lisp represents characters as integers. Change unless to when to collect the vowels instead.'},
  {group: 'Emacs Lisp idioms', id: 'conditions', file: 'examples/conditions.el', category: 'Errors',
    title: 'Recover from a sold-out show', manual: 'Handling-Errors.html',
    note: 'Each number in the vector is a separate booking request. The sold-out handler reads the shortfall from the error data.'},
  {group: 'Emacs Lisp idioms', id: 'matching', file: 'examples/matching.el', category: 'Pattern matching',
    title: 'Count warehouse stock', manual: 'pcase-Macro.html',
    note: 'Only unopened returns go back into stock. Change opened to unopened in the first return. How does the total change?'},
  {group: 'Emacs Lisp idioms', id: 'classes', file: 'examples/miriel-classes.el', category: 'EIEIO',
    title: 'Price a parcel by delivery speed', manual: 'https://www.gnu.org/software/emacs/manual/html_node/eieio/index.html',
    note: 'The express method adds a fee to the regular price. Change the default fee and see which parcels keep their old prices.'},
  {group: 'JavaScript', id: 'host', file: 'examples/host.el', category: 'Portability',
    title: 'Find the current host', manual: 'https://developer.mozilla.org/en-US/docs/Web/API/WorkerGlobalScope',
    note: 'This worksheet runs Elisp in a worker. Try the same expression in the terminal to see which branch it selects.'},
  {group: 'JavaScript', id: 'callbacks', file: 'examples/callbacks.el', category: 'Callbacks',
    title: 'Total the entries of a JavaScript array',
    manual: 'https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Array/forEach',
    note: 'The JavaScript array calls an ordinary Emacs Lisp closure once per entry.'},
  {group: 'JavaScript', id: 'response', file: 'examples/response.el', category: 'Promises',
    title: 'Read an offline weather report', manual: 'https://developer.mozilla.org/en-US/docs/Web/API/Response/json',
    note: 'Response.json() returns a promise. Use js-await to wait for the data, then read the fields with js-get.'},
  {group: 'JavaScript', id: 'urls', file: 'examples/urls.el', category: 'Exceptions',
    title: 'Extract host names from links', manual: 'https://developer.mozilla.org/en-US/docs/Web/API/URL/URL',
    note: 'The URL constructor throws on the second address. Catch js-error in Emacs Lisp and keep processing the list.'},
  {group: 'Debugging', id: 'arity', file: 'examples/arity.el', category: 'Diagnostics',
    title: 'Find the missing argument', manual: 'Argument-List.html',
    note: 'Hover over the underlined call. Add 7 as its second argument and evaluate for a total of 42.'},
];
