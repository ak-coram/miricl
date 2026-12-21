// INSPECT owns all live values in the worker. Use a single lifetime for
// each invocation and a new request ID for every turn, even on refresh.
const inspectorIds = new WeakMap(), inspectorQuestions = new Map();
let nextQuestion = 0;
export function onInspect({signal, header, rows, start, more, parent, message}) {
  if (signal.aborted) return Promise.resolve('q');
  const id = ++nextQuestion;
  let sessionId = inspectorIds.get(signal);
  if (!sessionId) {
    sessionId = id;
    inspectorIds.set(signal, sessionId);
    signal.addEventListener('abort', () => {
      inspectorQuestions.get(sessionId)?.resolve('q');
      inspectorQuestions.delete(sessionId);
      self.postMessage({type: 'inspect-close', sessionId});
    }, {once: true});
  }
  const parts = rows.map(({label, preview, selectable, keySelectable}) =>
    ({label, preview, selectable, keySelectable}));
  return new Promise(resolve => {
    inspectorQuestions.set(sessionId, {id, resolve});
    self.postMessage({type: 'inspect', sessionId, id, header, rows: parts, start, more, parent, message});
  });
}

export function inspectCommand(data) {
  const question = inspectorQuestions.get(data.sessionId);
  if (question && question.id === data.id && typeof data.command === 'string') {
    inspectorQuestions.delete(data.sessionId);
    question.resolve(data.command);
  }
}
