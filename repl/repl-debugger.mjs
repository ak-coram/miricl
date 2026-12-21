// Debugger dialog shared by the REPLs.
export function createReplDebugger({send, onStatus, isBusy, preferredLanguage, onFrame, diagnosticUI, editor, inspectLocals}) {
  let debuggerState;
  const debuggerSessions = new Map();
  const debuggerPane = document.getElementById('debugger');
  const debugFrame = document.getElementById('debug-frame');
  const debugThreads = document.getElementById('debug-threads');
  const debugViews = new Map();
  const condition = document.getElementById('debug-condition'), stack = document.getElementById('debug-stack');
  const stackDetails = document.getElementById('debug-stack-details');
  const frameSite = document.createElement('pre'), allFrames = document.createElement('details');
  if (diagnosticUI) {
    frameSite.id = 'debug-frame-site'; frameSite.hidden = true;
    document.getElementById('debug-form').after(frameSite);
    const title = document.createElement('summary'); title.textContent = 'All miricl frames';
    allFrames.id = 'debug-all-frames'; allFrames.hidden = true;
    allFrames.append(title, document.createElement('pre')); stackDetails.after(allFrames);
  }

  function debugView(sessionId = debuggerState?.sessionId) {
    if (!debugViews.has(sessionId)) debugViews.set(sessionId, {history: [], expression: '', arguments: ''});
    return debugViews.get(sessionId);
  }
  function saveDebugView() {
    if (!debuggerState) return;
    Object.assign(debugView(), {frame: debugFrame.value, stack: stackDetails.open, all: allFrames.open,
      expression: document.getElementById('debug-expression').value,
      arguments: document.getElementById('debug-arguments').value});
  }
  function showDebugFrame() {
    const frame = debuggerState?.frames.find(frame => frame.inspectable && frame.id === Number(debugFrame.value));
    onFrame?.(frame);
    document.getElementById('debug-form').textContent = frame?.form ?? '';
    const locals = document.getElementById('debug-locals');
    const state = debuggerState;
    locals.replaceChildren(...(frame?.locals ?? []).flatMap(({name, value}, index) => {
      const line = `  ${name} = ${value}`;
      if (!inspectLocals || frame.language) return [line, '\n'];
      const button = document.createElement('button');
      button.textContent = line;
      button.title = 'Inspect ' + name;
      button.disabled = !!debugView().command;
      button.onclick = () => state === debuggerState && debugCommand({op: 'inspect', frame: frame.id, index});
      return [button, '\n'];
    }));
    if (diagnosticUI) {
      if (!frame) frameSite.replaceChildren();
      frameSite.hidden = !frame || !diagnosticUI.render(frameSite, debuggerState.diagnostic, {editor, frame});
    }
    if (debuggerState) debugView().frame = debugFrame.value;
  }
  function showDebugHistory() {
    document.getElementById('debug-result').replaceChildren(...debugView().history.map(entry => {
      const item = document.createElement('div'); item.className = 'debug-evaluation';
      const input = document.createElement('pre'); input.className = 'input';
      input.textContent = `> ${entry.source}`;
      const result = document.createElement('pre');
      result.textContent = entry.result === undefined ? 'Evaluating…' : entry.result;
      item.append(input, result); return item;
    }));
  }
  function showDebugError() {
    const error = debugView().error;
    const message = document.getElementById('debug-command-error');
    message.hidden = !error;
    message.textContent = error ? `${error.op === 'restart' ? 'Restart failed' : 'Debugger command failed'}: ${error.message}` : '';
    document.getElementById('debug-arguments').setAttribute('aria-invalid', String(error?.op === 'restart'));
  }
  function updateDebugControls() {
    const waiting = !!debugView().command;
    for (const button of document.querySelectorAll('#debug-restarts button, #debug-locals button, [data-debug], #debug-abort'))
      button.disabled = waiting;
    document.getElementById('debug-evaluate').disabled = waiting || !debuggerState.frames.some(frame => frame.inspectable);
  }
  function debugCommand(command) {
    if (!debuggerState || debugView().command) return;
    const view = debugView();
    view.command = {...command, stopId: debuggerState.stopId};
    view.error = undefined;
    showDebugError();
    if (command.op === 'eval') {
      const entry = {source: command.source};
      view.history.push(entry); view.pending = entry;
      showDebugHistory();
    }
    updateDebugControls();
    send({type: 'debug-command', sessionId: debuggerState.sessionId,
      stopId: debuggerState.stopId, command});
  }
  function threadSessions() {
    const threads = new Map();
    for (const state of debuggerSessions.values()) {
      if (!threads.has(state.threadId) || threads.get(state.threadId).level < state.level)
        threads.set(state.threadId, state);
    }
    return [...threads.values()];
  }
  function showDebugger(state) {
    saveDebugView();
    const wasPaused = !!debuggerState;
    debuggerState = state;
    debuggerPane.hidden = !state;
    if (!state) {
      debugThreads.replaceChildren();
      condition.replaceChildren(); stack.replaceChildren(); frameSite.replaceChildren();
      allFrames.lastElementChild?.replaceChildren();
      debugFrame.replaceChildren();
      for (const id of ['debug-form', 'debug-locals', 'debug-restarts', 'debug-result', 'debug-command-error'])
        document.getElementById(id).replaceChildren();
      document.getElementById('debug-expression').value = document.getElementById('debug-arguments').value = '';
      if (debuggerPane.open) debuggerPane.close();
      if (wasPaused) onStatus(isBusy() ? 'Running…' : 'Ready');
      return;
    }
    const view = debugView();
    if (!debuggerPane.open) debuggerPane.showModal();
    document.getElementById('debug-title').textContent = `Debugger · level ${state.level}`;
    debugThreads.replaceChildren(...threadSessions().map(thread => {
      const button = document.createElement('button');
      button.id = `debug-thread-${thread.threadId}`;
      button.setAttribute('role', 'tab');
      button.setAttribute('aria-controls', 'debug-panel');
      button.setAttribute('aria-selected', String(thread.threadId === state.threadId));
      button.tabIndex = thread.threadId === state.threadId ? 0 : -1;
      button.textContent = `${thread.threadName} (#${thread.threadId})`;
      button.onclick = () => showDebugger(debuggerSessions.get(thread.sessionId));
      button.onkeydown = event => {
        const tabs = [...debugThreads.children], index = tabs.indexOf(button);
        const next = event.key === 'ArrowRight' ? (index + 1) % tabs.length
          : event.key === 'ArrowLeft' ? (index + tabs.length - 1) % tabs.length
          : event.key === 'Home' ? 0 : event.key === 'End' ? tabs.length - 1 : -1;
        if (next >= 0) { event.preventDefault(); tabs[next].click(); debugThreads.children[next].focus(); }
      };
      return button;
    }));
    document.getElementById('debug-panel').setAttribute('aria-labelledby', `debug-thread-${state.threadId}`);
    allFrames.lastElementChild?.replaceChildren();
    if (diagnosticUI && state.diagnostic) {
      condition.className = 'diagnostic';
      diagnosticUI.render(condition, state.diagnostic, {editor});
      stackDetails.open = !!view.stack;
      stackDetails.hidden = !diagnosticUI.render(stack, state.diagnostic, {editor, details: true, backtrace: state.backtrace});
      allFrames.hidden = state.diagnostic.language !== 'clojure' || !state.diagnostic.frames?.length;
      allFrames.open = !!view.all;
      if (!allFrames.hidden) diagnosticUI.render(allFrames.lastElementChild, state.diagnostic, {editor, details: 'all'});
    } else {
      condition.className = '';
      condition.textContent = `${state.condition.type}: ${state.condition.message}`;
      stack.textContent = state.backtrace; stackDetails.hidden = false; allFrames.hidden = true;
    }
    const inspectable = state.frames.filter(frame => frame.inspectable);
    debugFrame.replaceChildren(...inspectable.map(({id, name}) => {
      const option = document.createElement('option');
      option.value = String(id); option.textContent = `${String(id).padStart(2, ' ')}: ${name}`; return option;
    }));
    if (inspectable.some(frame => String(frame.id) === view.frame)) debugFrame.value = view.frame;
    else if (preferredLanguage) {
      const frame = inspectable.find(frame => frame.language === preferredLanguage);
      if (frame) debugFrame.value = String(frame.id);
    }
    document.getElementById('debug-unavailable').hidden = inspectable.length > 0;
    document.getElementById('debug-steps').hidden = !state.canStep;
    document.getElementById('debug-expression').value = view.expression;
    document.getElementById('debug-arguments').value = view.arguments;
    showDebugHistory();
    showDebugError();
    document.getElementById('debug-restarts').replaceChildren(...state.restarts.map(({id, name, description}) => {
      const button = document.createElement('button');
      button.textContent = `${String(id).padStart(2, ' ')}: ${name} — ${description}`;
      button.onclick = () => state === debuggerState && debugCommand({op: 'restart', frame: id, source: document.getElementById('debug-arguments').value,
        ...(preferredLanguage && debugFrame.value !== '' ? {frameId: Number(debugFrame.value)} : {})});
      return button;
    }));
    showDebugFrame();
    updateDebugControls();
    if (!wasPaused && preferredLanguage && inspectable.length)
      document.getElementById('debug-expression').focus();
    onStatus(`Paused · ${state.threadName} · debugger level ${state.level}`);
  }
  function debuggerEvent(event) {
    let selected = debuggerState?.sessionId;
    if (event.type === 'stopped') {
      debuggerSessions.set(event.stop.sessionId, event.stop);
      const view = debugViews.get(event.stop.sessionId);
      if (view && event.stop.result) {
        const result = event.stop.result;
        if (view.pending) {
          view.pending.result = [result.output, result.error ? `Error: ${result.error}` : result.values.join('\n')]
            .filter(Boolean).join('\n');
          view.pending = undefined;
        } else if (result.error) {
          view.error = {op: view.command?.op ?? view.error?.op, message: result.error};
        }
        view.command = undefined;
      }
      if (selected === undefined || event.stop.parentSessionId === selected) selected = event.stop.sessionId;
    } else {
      debuggerSessions.delete(event.sessionId);
      if (selected === event.sessionId) selected = event.parentSessionId;
    }
    showDebugger(debuggerSessions.get(selected) ?? threadSessions()[0]);
    if (event.type === 'closed') debugViews.delete(event.sessionId);
  }
  debuggerPane.oncancel = event => event.preventDefault();
  debugFrame.onchange = showDebugFrame;
  document.getElementById('debug-abort').onclick = () => debugCommand({op: 'abort'});
  document.getElementById('debug-evaluate').onclick = () => debugCommand({op: 'eval',
    frame: Number(debugFrame.value), source: document.getElementById('debug-expression').value});
  for (const button of document.querySelectorAll('[data-debug]'))
    button.onclick = () => debugCommand({op: button.dataset.debug});

  return {
    reset() {showDebugger(undefined); debuggerSessions.clear(); debugViews.clear();},
    message(data) {
      if (data.type === 'debugger') {debuggerEvent(data.event); return true;}
      if (data.type === 'debug-command-error') {
          const view = debugViews.get(data.sessionId);
          // Lisp command errors also arrive in a refreshed stop. Ignore the
          // duplicate rejection, and replies belonging to an older command.
          if (!view?.command || view.command.stopId !== data.stopId) return true;
          if (view.pending) { view.pending.result = `Error: ${data.message}`; view.pending = undefined; }
          else view.error = {op: view.command.op, message: data.message};
          view.command = undefined;
          if (debuggerState?.sessionId === data.sessionId) {
            showDebugHistory(); showDebugError(); updateDebugControls();
          }

        return true;
      }
      if (['result', 'error'].includes(data.type) && !debuggerSessions.size) showDebugger(undefined);
      return false;
    },
  };
}
