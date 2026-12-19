// One dialog for CL:INSPECT, including nested calls and debugger locals.
// The worker keeps the values. A button names a row in one displayed page.
export function worksheetInspector(worker) {
  const dialog = document.getElementById('inspector');
  const part = name => dialog.querySelector('#inspect-' + name);
  const panel = part('page'), header = part('header'), rows = part('rows');
  const message = part('message'), input = part('command');
  const lifetime = new AbortController(), {signal} = lifetime;
  const questions = new Map();
  let visible;

  function row({label, preview, selectable, keySelectable}, index) {
    const item = document.createElement('li'), value = document.createElement('button');
    value.className = 'part';
    value.disabled = !selectable;
    value.dataset.command = String(index);
    const fields = label ? [index + '.', label, preview] : [index + '.', preview];
    for (const text of fields) {
      const span = document.createElement('span');
      span.textContent = text;
      value.append(span);
    }
    item.append(value);
    if (keySelectable) {
      const key = document.createElement('button');
      key.className = 'key';
      key.dataset.command = '(:key ' + index + ')';
      key.textContent = 'Key';
      key.setAttribute('aria-label', 'Inspect key ' + label);
      item.append(key);
    }
    return item;
  }

  function close() {
    visible = undefined;
    if (dialog.open) dialog.close();
    header.textContent = message.textContent = input.value = '';
    rows.replaceChildren();
  }

  function display() {
    const page = questions.values().next().value;
    if (!page) return close();
    const typing = part('form').contains(document.activeElement);
    visible = page.sessionId;
    header.textContent = page.header;
    rows.replaceChildren(...page.rows.map(row));
    part('up').disabled = !page.parent;
    part('pages').hidden = !page.start && !page.more;
    part('prev').disabled = !page.start;
    part('next').disabled = !page.more;
    part('range').textContent = page.rows.length
      ? `Items ${page.start + 1}–${page.start + page.rows.length}` : 'No items';
    message.textContent = page.message;
    input.value = '';
    dialog.removeAttribute('aria-busy');
    if (!dialog.open) dialog.showModal();
    panel.scrollTop = message.scrollTop = 0;
    if (typing && page.message) input.focus();
    else panel.focus();
  }

  function answer(command) {
    const page = questions.get(visible);
    if (!page) return;
    questions.delete(visible);
    worker.postMessage({type: 'inspect-command', id: page.id, sessionId: visible, command});
    // Keep focus inside the modal between pages. When another thread is
    // waiting it gets its turn before the next request from this thread.
    if (questions.size) display();
    else dialog.setAttribute('aria-busy', 'true');
  }

  worker.addEventListener('message', ({data}) => {
    if (data.type === 'inspect') {
      questions.set(data.sessionId, data);
      if (questions.size === 1) display();
    } else if (data.type === 'inspect-close') {
      questions.delete(data.sessionId);
      if (visible === data.sessionId) display();
    } else if (!questions.size && dialog.open && ['debugger', 'result', 'error'].includes(data.type)) {
      // An evaluated command may itself enter the debugger.
      close();
    }
  }, {signal});
  dialog.addEventListener('cancel', event => {
    event.preventDefault();
    if (questions.size) answer('q');
    else close();
  }, {signal});
  dialog.addEventListener('click', event => {
    const button = event.target.closest('button[data-command]:enabled');
    if (button) answer(button.dataset.command);
  }, {signal});
  part('form').addEventListener('submit', event => {
    event.preventDefault();
    if (input.value.trim()) answer(input.value);
  }, {signal});
  dialog.addEventListener('keydown', event => {
    if (event.isComposing || event.altKey || event.ctrlKey || event.metaKey || event.target === input) return;
    if (['q', 'u', 'r'].includes(event.key)) {
      event.preventDefault();
      if (!event.repeat) answer(event.key);
    } else if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
      const buttons = [...rows.querySelectorAll('button:enabled')];
      const index = buttons.indexOf(event.target), down = event.key === 'ArrowDown';
      const next = index === -1 ? buttons.at(down ? 0 : -1) : buttons[index + (down ? 1 : -1)];
      if (next) {event.preventDefault(); next.focus();}
    }
  }, {signal});

  return () => {lifetime.abort(); questions.clear(); close();};
}
