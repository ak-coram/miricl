export const config = {
  name: 'miriclj', storageKey: 'miricl.miriclj.sessions.v1', draftKey: 'miricl.miriclj.draft.v1',
  // Previously recorded worksheets can still replay their selected mode.
  modes: ['native', 'hir'],
  allowSelection: true, inputHistory: true,
  storedResultPrefix: '(value) ',
  busyStatus: 'Evaluating…', rejectedMessage: 'Evaluation failed.', cancelledMessage: 'Evaluation cancelled.',
  manualBase: 'https://clojure.org/reference/',
};

export const examples = [
  {id: 'ledger', file: 'examples/ledger.clj', category: 'Persistent maps', title: 'Replay a double-entry journal', manual: 'data_structures#Maps',
    note: 'Change the refund from 10 to 16. Watch the daily cash balances and the total across accounts.'},
  {id: 'dispatch', file: 'examples/dispatch.clj', category: 'Destructuring', title: 'Brief a night train crew', manual: '../guides/destructuring',
    note: 'Give the shuttle a call sign and add a relief driver. Follow the nested map, route stops, rest bindings and defaults.'},
  {id: 'edges', file: 'examples/edges.clj', category: 'Stateful transducers', title: 'Detect threshold crossings', manual: 'transducers',
    note: 'Change the first sample in the second packet to 5. The detector remembers the previous packet and the second consumer stops after two crossings.'},
  {id: 'transfer', file: 'examples/transfer.clj', category: 'Refs and transactions', title: 'Unload a ship at a crowded dock', manual: 'refs',
    note: 'Raise the dock capacity. Compare each transfer receipt with the remaining cargo and dock inventory.'},
  {id: 'collision', file: 'examples/collision.clj', category: 'Multimethods', title: 'Dispatch a two-body encounter', manual: 'multimethods',
    note: 'Give the ship a specific method for comets and compare it with the rule inherited from rock.'},
  {id: 'probe', file: 'examples/probe.clj', category: 'Macros', title: 'Trace a sale without charging twice', manual: 'macros',
    note: 'The trace records source and value. Compare its stock update with the final inventory.'},
  {id: 'interval', file: 'examples/interval.clj', category: 'Protocols and types', title: 'Use a time window as a predicate', manual: 'datatypes',
    note: 'Move the closing tick to 15 and compare the width with the events admitted at either boundary.'},
  {id: 'greenhouse', file: 'examples/greenhouse.clj', category: 'Green threads', title: 'Fan out a sensor batch', manual: 'agents#_futures',
    note: 'Two futures wait for the same promise. Edit the delivered batch and compare the minimum, maximum and spread.'},
  {id: 'query', file: 'examples/query.clj', category: 'JavaScript interop', title: 'Edit a map link with the host URL API', manual: 'java_interop',
    note: 'Add a third tag. The JavaScript iterator calls a Clojure function for each query parameter.'},
  {id: 'invoice', file: 'examples/invoice.clj', category: 'Debugger', title: 'Find a missing invoice price', manual: 'special_forms#throw',
    note: 'At the error, evaluate (get prices sku) in price-line. Select subtotal and inspect paid. Return to the REPL, add :cable 4 to the price list, and rerun.'},
  {id: 'restarts', file: 'examples/restarts.clj', category: 'Conditions and restarts', title: 'Set a missing price or waive the charge', manual: 'https://www.lispworks.com/documentation/HyperSpec/Body/m_rst_ca.htm',
    note: 'Run (sale-with-conditions), then change the last line to (sale-with-try) to compare handler-bind with try/handle. Both supply 2 for the bulb. For the cable, choose use-price with [4] for a total of 32 or waive-charge with [] for 20. Add :cable 4 to estimates to finish automatically.'},
];
