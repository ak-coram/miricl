export const config = {
  name: 'miriclj', storageKey: 'miricl.miriclj.sessions.v1', draftKey: 'miricl.miriclj.draft.v1',
  allowSelection: true, inputHistory: true,
  storedResultPrefix: '(value) ',
  busyStatus: 'Evaluating…', rejectedMessage: 'Evaluation failed.', cancelledMessage: 'Evaluation cancelled.',
  manualBase: 'https://clojure.org/reference/',
};

export const examples = [
  {id: 'tally', file: 'tally.clj', category: 'Persistent maps', title: 'Count fruit', manual: 'data_structures#Maps',
    note: 'Change the starting count and run it again, or call (tally {} :plum) in the same session.'},
  {id: 'trail', file: 'trail.clj', category: 'Destructuring and threading', title: 'Trace a walking route', manual: '../guides/destructuring',
    note: 'Add [0 -2] to the moves and run again. Where does the trail end?'},
  {id: 'readings', file: 'readings.clj', category: 'Transducers', title: 'Sum checked rainfall', manual: 'transducers',
    note: 'Change the 90 mm reading to :checked? true. Both the accepted readings and their total update.'},
  {id: 'seats', file: 'seats.clj', category: 'Refs and transactions', title: 'Reserve a theater seat', manual: 'refs',
    note: 'Two guests ask for A1. Change the second request to A2 and inspect the guest list.'},
  {id: 'alerts', file: 'alerts.clj', category: 'Multimethods', title: 'Route garden alerts', manual: 'multimethods',
    note: 'Add (derive :garden/heat :garden/weather) before the rain rule. Which response does heat inherit?'},
  {id: 'observe', file: 'observe.clj', category: 'Macros', title: 'Show an expression and its value', manual: 'macros',
    note: 'Try (observe (* 6 7)) in the same session. The first item keeps the expression you typed.'},
  {id: 'box', file: 'box.clj', category: 'Protocols and types', title: 'A callable box', manual: 'datatypes',
    note: 'Define a Box with a label, look up its value, and call it as a function.'},
  {id: 'debug', file: 'debug.clj', category: 'Exceptions', title: 'Inspect an exception', manual: 'special_forms#throw',
    note: 'Inspect the stack trace, then choose “Return to the Clojure REPL” to continue the session.'},
];
