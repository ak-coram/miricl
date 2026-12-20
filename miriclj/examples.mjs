export const config = {
  name: 'miriclj', storageKey: 'miricl.miriclj.sessions.v1', draftKey: 'miricl.miriclj.draft.v1',
  // Previously recorded worksheets can still replay their selected mode.
  modes: ['native', 'hir'],
  allowSelection: true, inputHistory: true, defaultFile: 'repl.clj',
  storedResultPrefix: '(value) ',
  busyStatus: 'Evaluating…', rejectedMessage: 'Evaluation failed.', cancelledMessage: 'Evaluation cancelled.',
  manualBase: 'https://clojure.org/reference/',
};

const groups = {
  'Getting started': [
    {id: 'ledger', file: 'examples/ledger.clj', category: 'Persistent maps', title: 'Replay a double-entry journal', manual: 'data_structures#Maps',
      note: 'Change the refund from 10 to 16. Watch the daily cash balances and the total across accounts.'},
    {id: 'dispatch', file: 'examples/dispatch.clj', category: 'Destructuring', title: 'Brief a night train crew', manual: '../guides/destructuring',
      note: 'Give the shuttle a call sign and add a relief driver. Follow the nested map, route stops, rest bindings and defaults.'},
    {id: 'edges', file: 'examples/edges.clj', category: 'Stateful transducers', title: 'Detect threshold crossings', manual: 'transducers',
      note: 'Change the first sample in the second packet to 5. The detector remembers the previous packet and the second consumer stops after two crossings.'},
  ],
  'Diagnostics': [
    {id: 'delimiters', file: 'examples/delimiters.clj', category: 'Reader', title: 'Match a stray parenthesis', manual: 'reader',
      note: 'Follow the links to the closing parenthesis and its opener. Replace the ) after 6 with ] and rerun for 24 rolls.'},
    {id: 'diagnostics', file: 'examples/diagnostics.clj', category: 'Diagnostics', title: 'Count seven six-packs', manual: 'repl_and_main#_error_printing',
      note: 'Evaluate the order and follow the reported location. Replace quntity with quantity, then rerun to get 42 bottles.'},
    {id: 'gate', file: 'examples/gate.clj', category: 'Macroexpansion', title: 'Trace an incomplete ticket check', manual: 'macros',
      note: 'Inspect the generated if and follow scan to check-pass. Return to the REPL, add :enter and :wait after valid? in the list, then rerun for :enter.'},
    {id: 'crossing', file: 'examples/crossing.clj', category: 'Exception causes', title: 'Find out why a delivery stopped', manual: 'special_forms#try',
      note: 'Open the stack trace to find the original exception and the reopening time. Return to the REPL and reroute the last call via :west for :delivered.'},
    {id: 'forecast', file: 'examples/forecast.clj', category: 'JavaScript errors', title: 'Repair a price feed at the host boundary', manual: 'java_interop',
      note: 'Follow the JavaScript error to JSON.parse and inspect its caller. Return to the REPL, remove the space and EUR from the feed, then rerun for 28.'},
  ],
  'Debugger and traces': [
    {id: 'invoice', file: 'examples/invoice.clj', category: 'Debugger', title: 'Find a missing invoice price', manual: 'special_forms#throw',
      note: 'At the error, evaluate (get prices sku) in price-line. Select subtotal and inspect paid. Return to the REPL, add :cable 4 to the price list, and rerun.'},
    {id: 'restarts', file: 'examples/restarts.clj', category: 'Conditions and restarts', title: 'Set a missing price or waive the charge', manual: 'https://www.lispworks.com/documentation/HyperSpec/Body/m_rst_ca.htm',
      note: 'Run (sale-with-conditions), then change the last line to (sale-with-try) to compare handler-bind with try/handle. Both supply 2 for the bulb. For the cable, choose use-price with [4] for a total of 32 or waive-charge with [] for 20. Add :cable 4 to estimates to finish automatically.'},
    {id: 'braking', file: 'examples/braking.clj', category: 'HIR and native disassembly', title: 'Inspect a train’s stopping distance', manual: 'metadata',
      note: 'The first definition enables HIR stepping. The second retains its native Wasm listing. Compare their instructions, then change the speed from 20 to 30 m/s and re-evaluate.'},
  ],
  'Macros and dispatch': [
    {id: 'probe', file: 'examples/probe.clj', category: 'Macros', title: 'Trace a sale without charging twice', manual: 'macros',
      note: 'The trace records source and value. Compare its stock update with the final inventory.'},
    {id: 'collision', file: 'examples/collision.clj', category: 'Multimethods', title: 'Dispatch a two-body encounter', manual: 'multimethods',
      note: 'Give the ship a specific method for comets and compare it with the rule inherited from rock.'},
    {id: 'interval', file: 'examples/interval.clj', category: 'Protocols and types', title: 'Use a time window as a predicate', manual: 'datatypes',
      note: 'Move the closing tick to 15 and compare the width with the events admitted at either boundary.'},
  ],
  'Concurrency and interop': [
    {id: 'transfer', file: 'examples/transfer.clj', category: 'Refs and transactions', title: 'Unload a ship at a crowded dock', manual: 'refs',
      note: 'Raise the dock capacity. Compare each transfer receipt with the remaining cargo and dock inventory.'},
    {id: 'greenhouse', file: 'examples/greenhouse.clj', category: 'Green threads', title: 'Fan out a sensor batch', manual: 'agents#_futures',
      note: 'Two futures wait for the same promise. Edit the delivered batch and compare the minimum, maximum and spread.'},
    {id: 'inspection', file: 'examples/inspection.clj', category: 'Pretty-printing', title: 'Explore a live departure board', manual: 'java_interop',
      note: 'Compare the two views of the report. Remove :js false from the cached view to expand the board while the second destination stays lazy.'},
    {id: 'query', file: 'examples/query.clj', category: 'JavaScript interop', title: 'Edit a map link with the host URL API', manual: 'java_interop',
      note: 'Add a third tag. The JavaScript iterator calls a Clojure function for each query parameter.'},
    {id: 'chess', file: 'examples/chess.clj', category: 'JavaScript modules', title: 'Play the Orangutan Opening with chess.js',
      manual: 'https://github.com/jhlywa/chess.js#readme',
      note: 'Follow the bishops to b4 and e5. Change Black’s last move from Nf6 to Nc6 and compare the boards.'},
  ],
};

export const examples = Object.entries(groups).flatMap(([group, entries]) =>
  entries.map(example => ({group, ...example})));
