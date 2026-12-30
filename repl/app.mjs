import {examples, config} from './examples.mjs';
import {newSession, sessionStore, sharedSessionURL, sessionFromURL} from './session-store.mjs';
const $ = selector => document.querySelector(selector);
const source = $('#source'), answers = $('#answers'), status = $('#status'), evaluate = $('#evaluate');
const reports = config.diagnosticUI;
const editor = reports?.editor(source, examples, config.defaultFile);
const mode = $('#mode');
const defaultMode = config.defaultMode ?? 'lisp';
function inputMode(entry) {
  if (mode || config.defaultMode) return {mode: entry.mode ?? defaultMode};
  return config.modes?.includes(entry.mode) ? {mode: entry.mode} : {};
}
function restoreInput(entry) {
  editor?.invalidate();
  if (editor) {
    $('#example-note').hidden = true;
    $('#examples [aria-current]')?.removeAttribute('aria-current');
  }
  source.value = entry.source; answers.value = entry.answers ?? '';
  if (mode) mode.value = entry.mode ?? defaultMode;
  saveDraft(); source.focus();
}
function saveDraft() {
  if (!config.draftKey) return;
  try {localStorage.setItem(config.draftKey, JSON.stringify({source: source.value, ...inputMode({mode: mode?.value})}));} catch {}
}
if (config.draftKey) {
  try {
    const draft = JSON.parse(localStorage.getItem(config.draftKey) ?? 'null');
    if (typeof draft?.source === 'string') source.value = draft.source;
    if (mode && config.modes?.includes(draft?.mode)) mode.value = draft.mode;
  } catch {}
  source.addEventListener('input', saveDraft); mode?.addEventListener('change', saveDraft);
}
const history = $('#history'), prompt = $('#prompt'), answerText = $('#answer-text');
const startupPanel = $('#startup-panel');
function startupOutput(text) {
  if (!startupPanel || !text) return;
  const output = $('#startup-output');
  output.textContent = (output.textContent + text).slice(-12000);
  $('#startup-details').hidden = false;
}
function startupError(message, details = '') {
  if (!startupPanel) return;
  startupPanel.hidden = false; startupPanel.dataset.state = 'error';
  $('#startup-message').textContent = `${config.name} could not continue. Restart to try a fresh session.`;
  startupOutput([message, details].filter(Boolean).join('\n'));
  $('#startup-details').open = true;
}
let storageError, storage;
try {storage = localStorage;} catch (error) {storageError = error;}
const store = sessionStore(storage ?? {getItem: () => null, setItem: () => {throw storageError;}}, error => {
  storageError = error;
  $('#save-status').textContent = 'Browser storage is unavailable. Export to keep this session.';
}, config.storageKey);
let current = config.freshStart ? newSession() : structuredClone(store.current() ?? newSession());
for (const entry of current.entries) if (entry.state === 'running') entry.state = 'cancelled';
let worker, active, activeNode, ready = false, busy = false, viewing = current.entries.length > 0;
let recording = true, replay = null, evaluated = false;
let starting = false, readyAction;
let sharedImport = 0;
const debuggerUI = config.createDebugger?.({send: data => worker?.postMessage(data),
  onStatus: text => setStatus(text), isBusy: () => busy, diagnosticUI: reports, editor});
const inputHistory = [];
let inputHistoryIndex = 0, inputDraft = '';
function sendEvaluation(entry, selection = false) {
  evaluated = true;
  worker.postMessage({type: 'evaluate', source: entry.source, answers: entry.answers ?? '',
    ...inputMode(entry), ...editor?.begin(entry.source, selection, replay),
    ...config.evaluationOptions?.(entry, Boolean(replay))});
}
const setStatus = text => {status.textContent = text;};
function controls() {
  evaluate.disabled = !ready || busy || viewing;
  $('#resume').disabled = !ready || busy;
  $('#resume-bar').hidden = !viewing;
  $('#entry-count').textContent = `${current.entries.length} input${current.entries.length === 1 ? '' : 's'}`;
  if ($('#empty')) $('#empty').hidden = current.entries.length > 0;
  if ($('#stop')) $('#stop').disabled = !busy;
  if ($('#clear')) $('#clear').disabled = busy;
}
function savedList() {
  $('#sessions').replaceChildren();
  const sessions = store.list();
  if (!sessions.length) {const item = document.createElement('li'); item.textContent = 'No saved sessions yet.'; $('#sessions').append(item);}
  for (const session of sessions) {
    const item = document.createElement('li'), button = document.createElement('button');
    button.className = 'session-open';
    button.type = 'button'; button.textContent = session.name; button.setAttribute('aria-current', String(session.id === current.id));
    const detail = document.createElement('small');
    detail.textContent = `${session.entries.length} inputs · ${new Date(session.updated).toLocaleDateString()}`;
    button.append(detail); button.onclick = () => {$('#saved')?.hidePopover(); openSession(session.id);};
    const copy = document.createElement('button'); copy.type = 'button'; copy.className = 'session-copy'; copy.textContent = 'Copy link';
    copy.setAttribute('aria-label', `Copy link to ${session.name}`); copy.title = 'Copy share link';
    copy.onclick = () => {$('#saved')?.hidePopover(); copySessionLink(session);};
    item.append(button, copy);
    if (config.freshStart) {
      const remove = document.createElement('button');
      remove.type = 'button'; remove.className = 'session-delete'; remove.textContent = 'Delete';
      remove.setAttribute('aria-label', 'Delete ' + session.name);
      remove.onclick = () => {
        if (!store.remove(session.id)) return;
        if (session.id === current.id) {
          if (viewing) fresh();
          // Keep the live VM and prevent later output from recreating the recording.
          else if (recording) setRecording(false);
        }
        savedList();
      };
      item.append(remove);
    }
    $('#sessions').append(item);
  }
}
function save() {
  current.updated = Date.now();
  if (recording && current.entries.some(entry => entry.recorded !== false)
      && store.save({...current, entries: current.entries.filter(entry => entry.recorded !== false)})) $('#save-status').textContent = 'Saved in this browser.';
  else if (!storageError) $('#save-status').textContent = recording ? 'Recording is on.' : 'Recording is paused. Export to keep new inputs.';
  savedList(); controls();
}
const detailTitles = new Map([
  ['diagnostic-details', 'Stack trace and expansion details'],
  ['diagnostic-all', 'All miricl frames'],
  ['diagnostic-warning', 'Warning details'],
]);
// Measure once per frame after diagnostics, status changes and the timing
// line have taken up space. One evaluation can stream many chunks.
let scrollPending = false;
function scrollToOutput() {
  if (scrollPending) return;
  scrollPending = true;
  requestAnimationFrame(() => {
    scrollPending = false;
    history.scrollTop = history.scrollHeight;
  });
}
function append(text, className = '', node = activeNode) {
  const pre = document.createElement('pre'); pre.textContent = text; pre.className = className;
  if (className === 'input' || className === 'result' || className === '') config.highlight?.(pre, text);
  const title = detailTitles.get(className);
  if (title) {
    const disclosure = document.createElement('details'), summary = document.createElement('summary');
    summary.textContent = title;
    disclosure.append(summary, pre); node.append(disclosure);
  } else node.append(pre);
  scrollToOutput();
  return pre;
}
function recordDiagnostic(record, backtrace, className = 'error diagnostic', entry = active, node = activeNode) {
  // The transcript stores inert plain text. Only a live, unchanged input
  // can supply selection buttons, including after a worker round trip.
  function section(style, details = false) {
    const options = {editor, details, backtrace};
    const text = reports.text(record, {...options, history: record.language === 'clojure'});
    if (text) entry.outputs.push({text, className: style});
    if (text || reports.text(record, options)) {
      reports.render(append('', style, node), record, options);
    }
  }
  section(className);
  if (className === 'diagnostic-warning') return;
  section('diagnostic-details', true);
  if (record.language === 'clojure' && record.frames?.length) section('diagnostic-all', 'all');
}
function recordWarnings(data, entry = active, node = activeNode) {
  // Preserve the actual WARN text in output order. Its corresponding
  // source information lives in a separate, initially closed disclosure.
  if (reports) for (const warning of data.warnings ?? [])
    recordDiagnostic(warning, '', 'diagnostic-warning', entry, node);
}
function renderEntry(entry, index) {
  const node = document.createElement('li'), heading = document.createElement('div'); heading.className = 'entry-head';
  const label = document.createElement('span'); label.textContent = `input ${String(index + 1).padStart(2, '0')}`;
  if (mode) label.textContent += ` · ${config.modeLabels?.[entry.mode ?? defaultMode] ?? entry.mode ?? defaultMode}`;
  const reuse = document.createElement('button'); reuse.type = 'button'; reuse.textContent = 'Edit'; reuse.setAttribute('aria-label', `Edit input ${index + 1}`);
  reuse.onclick = () => restoreInput(entry);
  heading.append(label, reuse); node.append(heading); history.append(node); append(entry.source, 'input', node);
  for (const output of entry.outputs ?? []) {
    const prefix = config.storedResultPrefix;
    const text = output.className === 'result' && prefix && output.text.startsWith(prefix)
      ? output.text.slice(prefix.length) : output.text;
    append(text, output.className, node);
  }
  if (entry.state === 'cancelled') append(config.cancelledMessage ?? 'Calculation cancelled.', 'error', node);
  if (entry.milliseconds !== undefined) {const time = document.createElement('div'); time.className = 'entry-time'; time.textContent = `${entry.milliseconds} ms`; node.append(time);}
  return node;
}
function render() {
  history.replaceChildren(); current.entries.forEach(renderEntry); $('#session-name').value = current.name; savedList(); controls();
}
function cancel() {
  editor?.invalidate();
  if (active?.state === 'running') {active.state = 'cancelled'; append(config.cancelledMessage ?? 'Calculation cancelled.', 'error'); save();}
  active = null; activeNode = null; replay = null; readyAction = undefined; busy = false; prompt.hidden = true;
}
function start(onReady) {
  worker?.terminate(); debuggerUI?.reset(); ready = false; busy = false; evaluated = false; controls(); setStatus('Loading assets…');
  starting = true; readyAction = onReady;
  if (startupPanel) {
    startupPanel.hidden = false; startupPanel.dataset.state = 'loading';
    $('#startup-message').textContent = `Starting ${config.name}…`;
    $('#startup-output').textContent = ''; $('#startup-details').hidden = true; $('#startup-details').open = false;
  }
  const running = worker = config.createWorker ? config.createWorker() : new Worker('./worker.mjs', {type: 'module'});
  function failWorker(message, details) {
    // A worker can report a startup failure after opening a development
    // connection. Release it now and ignore any messages already queued.
    worker = undefined;
    running.terminate();
    starting = false; ready = false; readyAction = undefined; prompt.hidden = true;
    startupError(message, details);
  }
  running.onmessage = ({data}) => {
    if (worker !== running) return;
    if (debuggerUI?.message(data)) return;
    if (data.type === 'status') {setStatus(data.message); if (startupPanel && !ready) $('#startup-message').textContent = data.message;}
    if (data.type === 'ready') {
      starting = false; ready = true; if (startupPanel) startupPanel.hidden = true;
      controls(); setStatus(viewing ? 'Saved transcript — Resume to continue' : 'Ready');
      const action = readyAction; readyAction = undefined; action?.();
    }
    if (data.type === 'prompt') {
      if (replay) {
        const recorded = replay.entries[replay.index].replies?.[replay.replyIndex++];
        if (recorded !== undefined) {worker.postMessage({type: 'answer', text: recorded}); return;}
      }
      $('#question').textContent = data.question; prompt.hidden = false; answerText.value = ''; answerText.focus(); setStatus('Waiting for an answer');
    }
    if (data.type === 'output' && data.output) {
      if (!ready) startupOutput(data.output);
      else if (active && !replay) recordOutput(data.output);
      else if (config.backgroundOutput && !replay && current.entries.length)
        recordOutput(data.output, '', current.entries.at(-1), history.lastElementChild);
    }
    if (data.type === 'thread-error' && current.entries.length && !replay) {
      // A background failure must never settle the main submission.
      const entry = current.entries.at(-1), node = history.lastElementChild;
      if (data.output) recordOutput(data.output, '', entry, node);
      recordWarnings(data, entry, node);
      recordOutput('Background thread', 'notice', entry, node);
      if (reports && data.diagnostic) recordDiagnostic(data.diagnostic, data.backtrace, 'error diagnostic', entry, node);
      else recordOutput(data.message, 'error', entry, node);
      save();
    }
    if (data.type === 'result') {
      if (data.quit) {
        ready = false; running.terminate();
        if (replay) {replay = null; busy = false; viewing = true; controls(); setStatus('Session ended. Restart to continue.'); return;}
      }
      if (replay) {
        if (data.failed) {replay = null; busy = false; viewing = true; controls(); setStatus(`Resume stopped: ${config.rejectedMessage ?? 'Input failed.'}`);}
        else {replay.index++; replayNext();}
        return;
      }
      if (active) {
        if (data.output) recordOutput(data.output);
        recordWarnings(data);
        for (const result of data.results ?? []) {
          recordOutput(result.label ? `(${result.label.toLowerCase()}) ${result.text}` : result.text, 'result');
        }
        if (data.incomplete && reports && data.pending) recordDiagnostic(data.pending, '', 'notice diagnostic');
        else if (data.failed && reports && data.diagnostic) recordDiagnostic(data.diagnostic, data.backtrace);
        else if (data.failed) recordOutput(data.errorMessage ?? config.rejectedMessage ?? 'Input failed.', 'error');
        if (data.notice) recordOutput(data.notice, 'notice');
        active.state = data.failed ? 'error' : 'complete'; active.milliseconds = data.milliseconds;
        const time = document.createElement('div'); time.className = 'entry-time'; time.textContent = `${data.milliseconds} ms`; activeNode.append(time);
        scrollToOutput();
        active = null; activeNode = null; busy = false; save(); setStatus(data.status ?? (data.failed ? (config.rejectedMessage ?? 'Input failed.') : `${data.milliseconds} ms`)); source.focus();
      }
    }
    if (data.type === 'error') {
      if (!ready || data.fatal) failWorker(data.message, [data.output, data.backtrace].filter(Boolean).join('\n'));
      if (replay) {replay = null; busy = false; viewing = true; controls(); setStatus(`Resume stopped: ${data.message}`); return;}
      if (active) {
        if (data.output) recordOutput(data.output);
        recordWarnings(data);
        if (reports && data.diagnostic) recordDiagnostic(data.diagnostic, data.backtrace);
        else {
          recordOutput(data.message, 'error');
          if (data.backtrace) recordOutput(data.backtrace, 'error');
        }
        active.state = 'error'; active = null; activeNode = null; busy = false; save();
      }
      setStatus(reports && data.diagnostic ? config.rejectedMessage : data.message); controls();
    }
  };
  running.onerror = event => {
    if (worker !== running) return;
    failWorker(event.message);
    busy = false; replay = null;
    if (active) {recordOutput(event.message, 'error'); active.state = 'error'; active = null; activeNode = null; save();}
    setStatus(event.message); controls();
  };
  if (running.start) running.start();
  else running.postMessage({type: 'start'});
}
function prepareSession() {
  // Reading a transcript does not touch the Lisp world. Reuse both an idle VM
  // and an in-progress startup until an input has actually been evaluated.
  if (worker && !evaluated && (ready || starting)) {
    controls(); if (ready) setStatus(viewing ? 'Saved transcript — Resume to continue' : 'Ready');
  } else start();
}
function recordOutput(text, className = '', entry = active, node = activeNode) {
  const previous = entry.outputs.at(-1);
  if (className === '' && previous?.className === className && node.lastElementChild?.tagName === 'PRE') {
    previous.text += text; node.lastElementChild.append(text);
    scrollToOutput();
  } else {entry.outputs.push({text, className}); append(text, className, node);}
  save();
}
function openSession(id) {
  sharedImport++;
  cancel(); const session = store.select(id); if (!session) return;
  current = structuredClone(session); viewing = current.entries.length > 0; render(); prepareSession();
}
function fresh(forceRestart = false) {
  sharedImport++;
  cancel(); current = newSession(); viewing = false; source.value = ''; answers.value = '';
  if (config.freshStart) {
    inputHistory.length = inputHistoryIndex = 0; inputDraft = '';
    $('#example-note').hidden = true;
    $('#examples [aria-current]')?.removeAttribute('aria-current');
  }
  if (mode) mode.value = defaultMode;
  saveDraft(); render(); if (forceRestart) start(); else prepareSession();
}
function replayNext() {
  if (!replay) return;
  if (replay.index >= replay.entries.length) {replay = null; busy = false; viewing = false; controls(); setStatus('Session restored'); source.focus(); return;}
  const entry = replay.entries[replay.index]; replay.replyIndex = 0;
  setStatus(`Restoring input ${replay.index + 1}/${replay.entries.length}…`);
  sendEvaluation(entry);
}
$('#resume').onclick = () => {
  sharedImport++;
  cancel(); const entries = current.entries.filter(entry => entry.state === 'complete');
  const restore = () => {busy = true; replay = {entries, index: 0, replyIndex: 0}; controls(); replayNext();};
  if (ready && !evaluated) restore(); else start(restore);
};
$('#form').onsubmit = event => {
  event.preventDefault(); if (evaluate.disabled || !source.value.trim()) return;
  const selection = config.allowSelection && source.selectionStart !== source.selectionEnd;
  const input = selection ? source.value.slice(source.selectionStart, source.selectionEnd) : source.value;
  if (!input.trim()) return;
  if (inputHistory.at(-1) !== input) inputHistory.push(input);
  inputHistoryIndex = inputHistory.length; inputDraft = source.value;
  active = {source: input, answers: answers.value, replies: [], outputs: [], state: 'running', recorded: recording};
  if (selection && config.selectionOptions) Object.assign(active, config.selectionOptions(source.value));
  Object.assign(active, inputMode({mode: mode?.value})); saveDraft();
  current.entries.push(active); activeNode = renderEntry(active, current.entries.length - 1);
  busy = true; save(); setStatus(config.busyStatus ?? 'Calculating…');
  sendEvaluation(active, selection);
};
source.addEventListener('keydown', event => {
  if (event.isComposing) return;
  if ((event.ctrlKey || event.metaKey) && event.key === 'Enter') {
    event.preventDefault(); event.stopPropagation(); $('#form').requestSubmit();
  }
  else if (config.inputHistory && event.altKey && ['ArrowUp', 'ArrowDown'].includes(event.key)) {
    event.preventDefault(); event.stopPropagation(); if (!inputHistory.length) return;
    if (inputHistoryIndex === inputHistory.length) inputDraft = source.value;
    editor?.invalidate();
    inputHistoryIndex = Math.max(0, Math.min(inputHistory.length, inputHistoryIndex + (event.key === 'ArrowUp' ? -1 : 1)));
    source.value = inputHistoryIndex === inputHistory.length ? inputDraft : inputHistory[inputHistoryIndex];
    source.setSelectionRange(source.value.length, source.value.length); saveDraft();
  }
}, true);
$('#new').onclick = () => fresh();
$('#restart').onclick = () => fresh(true);
if ($('#stop')) $('#stop').onclick = () => fresh(true);
if ($('#clear')) $('#clear').onclick = () => {
  if (busy) return;
  editor?.invalidate();
  current.entries = []; viewing = false; render();
  if (recording) store.save(current);
};
function setRecording(enabled) {
  recording = enabled;
  $('#record').setAttribute('aria-pressed', String(recording));
  $('#record').textContent = recording ? 'Recording' : 'Record';
  save();
}
$('#record').onclick = () => setRecording(!recording);
$('#session-name').oninput = () => {current.name = $('#session-name').value.trim() || 'Untitled session'; save();};
$('#remove').onclick = () => {if (store.remove(current.id)) fresh();};
$('#export').onclick = () => {
  const url = URL.createObjectURL(new Blob([JSON.stringify({version: 1, session: current}, null, 2)], {type: 'application/json'}));
  const link = document.createElement('a'); link.href = url; link.download = `${current.name.replace(/[^\p{L}\p{N}_-]+/gu, '-').slice(0, 80) || `${config.name.toLowerCase()}-session`}.json`;
  link.click(); setTimeout(() => URL.revokeObjectURL(url), 1000);
};
async function copySessionLink(session, draft) {
  let url;
  try {url = await sharedSessionURL(session, location.href, config.storageKey, {modes: config.modes, draft});}
  catch (error) {$('#save-status').textContent = error.message; return;}
  try {
    await navigator.clipboard.writeText(url);
    if ($('#share-link')) $('#share-link').hidden = true;
    $('#save-status').textContent = 'Session link copied.';
  } catch {
    let field = $('#share-link');
    if (!field) {
      field = document.createElement('textarea'); field.id = 'share-link'; field.readOnly = true;
      field.rows = 3; field.setAttribute('aria-label', 'Session share link'); $('#save-status').after(field);
    }
    field.hidden = false; field.value = url; field.focus(); field.select();
    $('#save-status').textContent = 'Select and copy this session link.';
  }
}
$('#share').onclick = () => copySessionLink(current, config.shareInput ? source.value : undefined);
async function importSharedSession() {
  const request = ++sharedImport, href = location.href;
  let session;
  try {session = await sessionFromURL(href, config.storageKey, config.modes ?? []);}
  catch (error) {
    if (request !== sharedImport || href !== location.href) return true;
    $('#save-status').textContent = error.message; return false;
  }
  // An older asynchronous decode must not replace a newer navigation or a
  // session the user has opened while decompression was in progress.
  if (request !== sharedImport || href !== location.href) return true;
  if (!session) return false;
  const {draft, ...transcript} = session;
  cancel(); current = transcript; viewing = current.entries.length > 0;
  if (config.shareInput && draft !== undefined) {
    restoreInput({source: draft});
    // A standalone example has no recording to save or resume. Keep its
    // fragment so a reload can reopen the example, even without storage.
    if (!viewing) {
      $('#save-status').textContent = 'Shared input loaded.';
      render(); prepareSession(); return true;
    }
  }
  const saved = store.save(current);
  render();
  if (saved) {
    $('#save-status').textContent = 'Shared session saved in this browser. Resume to continue.';
    // Consume the fragment so reloading does not import another copy.
    const url = new URL(location.href), fragment = new URLSearchParams(url.hash.slice(1));
    fragment.delete('session'); url.hash = fragment.toString();
    window.history.replaceState(window.history.state, '', url);
  }
  prepareSession(); return true;
}
function answer() {
  const text = answerText.value;
  if (replay) {replay.entries[replay.index].replies ??= []; replay.entries[replay.index].replies.push(text); save();}
  else if (active) {active.replies.push(text); save();}
  prompt.hidden = true; setStatus(config.busyStatus ?? 'Calculating…'); worker.postMessage({type: 'answer', text});
}
$('#answer').onclick = answer;
answerText.onkeydown = event => {if (event.key === 'Enter') {event.preventDefault(); answer();}};
const shelves = new Map();
function exampleShelf(group) {
  if (!group) return $('#examples');
  if (!shelves.has(group)) {
    const section = document.createElement('details');
    section.className = 'example-group';
    section.open = shelves.size === 0;
    const summary = document.createElement('summary');
    const count = document.createElement('span');
    count.textContent = examples.filter(example => example.group === group).length;
    summary.append(group, count);
    const items = document.createElement('div');
    items.className = 'examples';
    section.append(summary, items);
    $('#examples').append(section);
    shelves.set(group, items);
  }
  return shelves.get(group);
}
for (const example of examples) {
  const button = document.createElement('button'); button.type = 'button'; button.className = 'example'; button.dataset.example = example.id;
  const category = document.createElement('span'); category.textContent = example.category; button.append(category, example.title);
  button.onclick = () => {
    $('#shelf')?.hidePopover();
    restoreInput({source: example.code, mode: example.mode});
    if (editor) {
      button.setAttribute('aria-current', 'true');
      source.setSelectionRange(0, 0);
    }
    $('#example-note').replaceChildren(document.createTextNode(example.note + ' '));
    const link = document.createElement('a');
    link.href = example.manual.startsWith('https://') ? example.manual : config.manualBase + example.manual;
    link.target = '_blank'; link.rel = 'noopener'; link.textContent = 'Documentation ↗';
    $('#example-note').append(link); $('#example-note').hidden = false; source.focus();
  };
  exampleShelf(example.group).append(button);
}
window.addEventListener('pagehide', save);
window.addEventListener('hashchange', importSharedSession);
render(); importSharedSession().then(imported => {if (!imported) prepareSession();});
