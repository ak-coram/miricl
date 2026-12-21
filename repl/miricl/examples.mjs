// Examples embedded in the standalone browser REPL.
export const config = {name: 'Common Lisp', storageKey: 'miricl.lisp.sessions.v1',
  allowSelection: true, inputHistory: true, backgroundOutput: true,
  busyStatus: 'Evaluating…', rejectedMessage: 'Evaluation failed.', cancelledMessage: 'Evaluation cancelled.',
  manualBase: 'https://www.lispworks.com/documentation/HyperSpec/'};

const exampleGroups = {
  "Getting started": [
    ["arithmetic", "NUMBERS", "Exact arithmetic and multiple values"],
    ["function", "FUNCTIONS", "Factorial, defined here"],
    ["loop", "ITERATION", "A loop that prints and collects"],
  ],
  "Diagnostics": [
    ["receipt", "ARGUMENTS", "Weigh a parcel without changing its label",
      "Follow the error link to the third weight. Remove just those quotes and rerun for 42. Check that the parcel label still prints.",
      "Body/f_pl.htm"],
    ["bindings", "BINDINGS", "Compare two definitions of WIDTH",
      "Follow both locations in the report. Change the second width to height and rerun for an area of 40.",
      "Body/s_let_l.htm"],
    ["seats", "ARRAY BOUNDS", "Locate a seat outside the map",
      "The report names axis 1, the column. Change the last index from 3 to 2 and rerun to find seat :B3.",
      "Body/f_aref.htm"],
    ["timetable", "DESTRUCTURING", "Find the missing part of a delay",
      "Follow the macro call. Its second argument needs two numbers. Change (15) to (0 15) and rerun for 95 minutes.",
      "Body/03_dd.htm"],
    ["diagnostics", "DIAGNOSTICS", "Fix a type error during macroexpansion",
      "Inspect FORM and QUANTITY. Enter (list 7) for STORE-VALUE, then fix the call and rerun for 42.",
      "Body/m_check_.htm"],
  ],
  "Compiler and warnings": [
    ["compiler-notes", "COMPILER NOTES", "Find a typo before running the function",
      "Compare the name hint and unused parameter. Correct wieght to weight. Both runs return (T NIL NIL) because notes leave the compiler’s warning and failure flags clear.",
      "Body/f_cmp.htm"],
    ["stock", "WARNINGS", "Trace a warning without stopping the order",
      "Evaluate and open Warning details. Follow the call, lower the request from 8 to 6, then rerun for 4 units left and no warning.",
      "Body/f_warn.htm"],
    ["compilation", "COMPILER", "Compile and disassemble"],
  ],
  "Debugger and traces": [
    ["debugger", "DEBUGGING", "A price, a restart and two threads"],
    ["cost", "DEBUG 2", "Trace an invoice from a call to its listing",
      "Evaluate the whole input, then select just (invoice \"five\") in the comment and evaluate the selection.",
      "Body/f_disass.htm"],
  ],
  "Browser": [
    ["inspection", "JAVASCRIPT VALUES", "Explore a live departure board",
      "Open departures and select a train. Quit to compare pprint on the Lisp report with js:pprint on the board. Try changing *print-right-margin*.",
      "Body/f_inspec.htm"],
    ["chess", "JAVASCRIPT MODULES", "Play the Orangutan Opening with chess.js",
      "Follow the bishops to b4 and e5. Change Black’s last move from Nf6 to Nc6 and compare the boards.",
      "https://github.com/jhlywa/chess.js#readme"],
    ["environment", "BROWSER", "Inspect the browser environment"],
    ["timeout", "CALLBACKS", "A Lisp closure on a timer"],
  ],
};

export const examples = Object.entries(exampleGroups).flatMap(([group, entries]) =>
  entries.map(([id, category, title, note, manual]) => ({
    group, id, category, title, note: note ?? 'Edit the example and evaluate it in your session.',
    manual: manual ?? 'Front/index.htm', source: 'Common Lisp HyperSpec',
    file: `examples/${id}.lisp`,
  })));
