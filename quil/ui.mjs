const byId = id => document.getElementById(id);
const source = byId("source");
const example = byId("example");
const shots = byId("shots");
const target = byId("target");
const program = byId("program");
const examples = new Map([
  ["Quantum teleportation", `# Teleport qubit 2 to 1.
# Qubit 1 is the middle bit.
DECLARE ro BIT[2]
# Uncomment X 2 to send 1.
# X 2

# Prepare a Bell pair.
H 0
CNOT 0 1

# Measure qubits 2 and 0.
CNOT 2 0
H 2
MEASURE 2 ro[0]
MEASURE 0 ro[1]

# Correct qubit 1.
JUMP-UNLESS @skip ro[1]
X 1
LABEL @skip
JUMP-UNLESS @end ro[0]
Z 1
LABEL @end`],
  ["Bell pair", "H 0\nCNOT 0 1"],
  ["Bit flip", "X 0"],
  ["Phase shift", "H 0\nS 0"],
  ["GHZ state", "H 0\nCNOT 0 1\nCNOT 1 2"],
  ["Measure bit", `DECLARE ro BIT[1]
X 0
MEASURE 0 ro[0]
RESET
JUMP-UNLESS @done ro[0]
X 1
LABEL @done`]
]);
for (const name of examples.keys()) example.add(new Option(name));
source.defaultValue = examples.get(example.value);

const headings = {run: "Measurements", state: "State amplitudes", compile: "Compiled Quil"};
const percent = new Intl.NumberFormat("en-US", {style: "percent", maximumFractionDigits: 2});
let worker, pending, timeout, lastMode;
let loaded = false;
let sequence = 0;
let autoRun = true;

function controls() {
  for (const type of Object.keys(headings)) byId(type).disabled = !loaded || !!pending;
  byId("stop").hidden = !pending;
}

function output(heading, status, hint = "") {
  byId("heading").textContent = heading;
  byId("status").textContent = status;
  const report = byId("report");
  for (const item of report.children) item.hidden = true;
  byId("hint").textContent = hint;
  byId("hint").hidden = !hint;
  report.scrollTo(0, 0);
}

function ready() {
  output("Output", "Ready", "Run the program to sample all qubits. Each shot gives one bit string.");
}

function closeWorker() {
  clearTimeout(timeout);
  worker?.terminate();
  worker = pending = null;
  loaded = false;
  controls();
}

function showError(message, fatal = false) {
  if (fatal) closeWorker();
  output("Output", fatal ? "Worker unavailable" : "Error");
  byId("error").textContent = message;
  byId("error").hidden = false;
  byId("retry").hidden = !fatal;
}

function rowFor(body, bits) {
  const row = body.insertRow();
  const label = document.createElement("th");
  label.scope = "row";
  label.textContent = bits;
  row.append(label);
  return row;
}

function measurements(counts, total) {
  const table = byId("counts");
  const body = table.tBodies[0];
  body.replaceChildren();
  for (const [bits, count] of counts) {
    const row = rowFor(body, bits);
    const cell = row.insertCell();
    cell.className = "scale";
    const track = document.createElement("div");
    const bar = document.createElement("div");
    track.className = "track";
    bar.className = "bar";
    bar.style.width = 100 * count / total + "%";
    track.append(bar);
    cell.append(track);
    row.insertCell().textContent = percent.format(count / total);
    row.insertCell().textContent = count;
  }
  table.hidden = false;
}

function amplitudes(values) {
  const table = byId("amplitudes");
  const body = table.tBodies[0];
  body.replaceChildren();
  const probability = values.every(row => Number.isFinite(row[3]));
  byId("probability").hidden = !probability;
  for (const [bits, real, imaginary, chance] of values) {
    const row = rowFor(body, "|" + bits + "⟩");
    for (const part of [real, imaginary]) {
      const cell = row.insertCell();
      cell.textContent = Number(part.toPrecision(6));
      cell.title = part;
    }
    if (probability) {
      const cell = row.insertCell();
      cell.textContent = percent.format(chance);
      cell.title = chance;
    }
  }
  table.hidden = false;
}

function result(data, request) {
  const summary = [];
  function add(value, unit) {
    if (value !== undefined) summary.push(value + " " + unit + (value === 1 ? "" : "s"));
  }
  add(data.qubits, "qubit");
  add(data.instructions, "instruction");
  if (request.type === "run") add(request.shots, "shot");
  if (request.type === "compile") {
    summary.unshift(target.selectedOptions[0].text);
    add(data.swaps, "swap");
  }
  output(headings[request.type], summary.join(" · ") || "Done");
  if (request.type === "run") measurements(data.counts, request.shots);
  if (request.type === "state") amplitudes(data.amplitudes);
  if (request.type === "compile") {
    byId("compiled").textContent = data.source;
    byId("compiled").hidden = false;
  }
}

function execute(type) {
  if (pending || !loaded || !source.reportValidity()) return;
  if (type === "run" && !shots.reportValidity()) return;
  pending = {
    id: ++sequence, type, source: source.value,
    shots: type === "run" ? shots.valueAsNumber : Number(shots.defaultValue)
  };
  if (type === "compile") pending.target = target.value;
  lastMode = type;
  controls();
  output(headings[type], type === "compile" ? "Compiling…" : "Running…");
  // QVM checks its deadline between instructions. Parsing and compilation
  // can also keep the worker busy, so stop it from the main thread.
  timeout = setTimeout(() => showError(
    "The request timed out after 60 seconds. Restart the worker and try a shorter program.", true
  ), 60_000);
  worker.postMessage(pending);
}

function receive(data) {
  if (data.id !== undefined && data.id !== pending?.id) return;
  if (data.type === "progress") {
    byId("status").textContent = data.message;
  } else if (data.type === "ready") {
    clearTimeout(timeout);
    if (!Array.isArray(data.capabilities) || !Object.keys(headings).every(type => data.capabilities.includes(type))) {
      showError("The worker did not load all QVM and quilc operations.", true);
      return;
    }
    loaded = true;
    controls();
    ready();
    if (autoRun && source.value === source.defaultValue && shots.value === shots.defaultValue) execute("run");
    autoRun = false;
  } else if (data.type === "error" && !pending) {
    showError(data.message, true);
  } else if (pending && (data.type === "result" || data.type === "error")) {
    clearTimeout(timeout);
    const request = pending;
    pending = null;
    controls();
    // The editor stays usable while a request is running.
    if (request.source !== source.value ||
        (request.type === "run" && request.shots !== shots.valueAsNumber) ||
        (request.type === "compile" && request.target !== target.value)) {
      ready();
    } else if (data.type === "error") {
      showError(data.message);
    } else {
      result(data, request);
    }
  }
}

function start() {
  closeWorker();
  output("Output", "Loading…", "You can edit the program while QVM loads.");
  try {
    const next = new Worker(new URL("./worker.mjs", import.meta.url), {type: "module"});
    worker = next;
    timeout = setTimeout(() => showError(
      "Loading QVM and quilc timed out. Check your connection and restart the worker.", true
    ), 120_000);
    next.onmessage = event => {
      if (worker === next) receive(event.data);
    };
    next.onerror = event => {
      if (worker === next) showError(event.message || "Unable to start the Quil worker.", true);
    };
  } catch (error) {
    showError(error.message, true);
  }
}

function edited(event) {
  if (event?.target === target && lastMode !== "compile") return;
  autoRun = false;
  if (event?.target === shots && lastMode !== "run") return;
  if (loaded && !pending && byId("hint").hidden) ready();
}

example.addEventListener("change", () => {
  source.value = examples.get(example.value);
  edited();
});
source.addEventListener("input", () => {
  // Keep the current edit available when switching between examples.
  const draft = "Your program";
  if (!examples.has(draft)) example.add(new Option(draft));
  examples.set(draft, source.value);
  example.value = draft;
  edited();
});
shots.addEventListener("input", edited);
target.addEventListener("change", edited);
source.addEventListener("keydown", event => {
  if (event.key === "Enter" && (event.ctrlKey || event.metaKey)) {
    event.preventDefault();
    execute("run");
  }
});
program.addEventListener("submit", event => {
  event.preventDefault();
  execute("run");
});
byId("state").addEventListener("click", () => execute("state"));
byId("compile").addEventListener("click", () => execute("compile"));
byId("stop").addEventListener("click", start);
byId("retry").addEventListener("click", start);
start();
