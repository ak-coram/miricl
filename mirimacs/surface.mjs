import {browserKey, bufferTarget, cells, characterAt, layout, mouseTarget, displayTimers, rgb,
  startDrag, startWindowDrag, windowTarget} from './display.mjs';
import {canvasDisplay} from './canvas.mjs';

// Validate a single CSS font value with the same engine that will
// paint it. A proportional font would break cursor and mouse geometry.
function setGridFont(editor, font) {
  const {style} = editor;
  if (font === undefined) {
    style.removeProperty('font');
    style.removeProperty('--line');
    return true;
  }
  const probe = document.createElement('span');
  probe.style.position = 'absolute';
  probe.style.visibility = 'hidden';
  probe.style.font = font;
  if (!probe.style.fontFamily || !probe.style.fontSize) return false;
  // Resolve relative sizes against the same parent as the editor.
  editor.parentElement.append(probe);
  try {
    const computed = getComputedStyle(probe);
    probe.textContent = 'i';
    const width = probe.getBoundingClientRect().width;
    probe.textContent = 'W';
    if (!width || probe.getBoundingClientRect().width !== width) return false;
    const line = computed.lineHeight === 'normal' ? '1.25em' : computed.lineHeight;
    if (!parseFloat(line)) return false;
    style.font = probe.style.font;
    style.fontVariantLigatures = 'none';
    style.setProperty('--line', line);
    style.lineHeight = 'var(--line)';
    return true;
  } finally { probe.remove(); }
}

function drawEcho(echo, view) {
  const {rows, screen, faces} = view;
  const color = value => rgb(value) ? value : 'var(--' + value + ')';
  const content = document.createDocumentFragment();
  for (let i = rows + 1; i < screen.length; ++i) {
    if (i > rows + 1) content.append('\n');
    let start = 0;
    const runs = faces[i];
    for (let j = 0; j < runs?.length; j += 3) {
      const face = runs[j + 2], span = document.createElement('span');
      const [fg, bg] = Array.isArray(face) ? face : [face];
      if (fg !== false) span.style.color = color(fg);
      if (bg !== undefined) span.style.backgroundColor = color(bg);
      span.textContent = screen[i].slice(runs[j], runs[j + 1]);
      content.append(screen[i].slice(start, runs[j]), span);
      start = runs[j + 1];
    }
    content.append(screen[i].slice(start));
  }
  echo.replaceChildren(content);
}

// One surface per graphical frame. A local driver can reply through
// receive directly. The browser driver reconstructs full frames first.
export function startSurface({dispatch, close, desktop = false, draw: afterDraw}) {
  const byId = id => document.getElementById(id);
  const lines = byId('lines'), input = byId('input'), mode = byId('mode'), echo = byId('echo');
  const selection = byId('selection'), help = byId('help');
  const ctrl = byId('ctrl'), meta = byId('meta'), superKey = byId('super');
  if (desktop) {
    document.body.dataset.desktop = '';
    // Never replace a trusted desktop frame with a dropped page or file.
    document.ondragover = document.ondrop = event => event.preventDefault();
  }
  const cursor = document.createElement('span');
  cursor.className = 'cursor';
  const highlight = document.createElement('span');
  highlight.className = 'mouse-face';
  const canvas = canvasDisplay(byId('buffer'));
  let columns, rows, cell, view, latest, scheduled, density, revision, hostError, stopped, redraw, font;
  const schedule = displayTimers(send);
  let wheel = 0, pendingWheel;

  function flushWheel() {
    const amount = Math.trunc(wheel);
    wheel -= amount;
    if (amount && !input.disabled) dispatch({kind: 'wheel', value: String(amount), columns, rows}, receive);
  }

  function send(kind, value = '', width = columns, height = rows, primary) {
    if (stopped) return;
    // Keep the tail of a wheel burst ahead of later keys or buffer changes.
    if (pendingWheel !== undefined) {
      cancelAnimationFrame(pendingWheel);
      pendingWheel = undefined;
      flushWheel();
    }
    columns = width;
    rows = height;
    dispatch({kind, value, columns, rows, primary}, receive);
  }

  function size() {
    if (stopped) return;
    cell = byId('measure').getBoundingClientRect();
    if (!cell.width || !cell.height) return;
    // Moving the window to another display can change the pixel ratio
    // without changing the viewport's dimensions in CSS pixels.
    if (!density?.matches) {
      density = matchMedia('(resolution: ' + devicePixelRatio + 'dppx)');
      density.addEventListener('change', size, {once: true});
    }
    canvas.resize(cell);
    const nextColumns = Math.max(1, Math.floor(lines.clientWidth / cell.width));
    // Measure the full frame. Resizing the minibuffer alone must not
    // feed back to the editor as a smaller host window.
    const available = byId('editor').getBoundingClientRect().height - mode.getBoundingClientRect().height;
    const nextRows = Math.max(1, Math.floor(available / cell.height) - 1);
    if (nextColumns === columns && nextRows === rows) return;
    cancelWindowDrag();
    send(rows === undefined ? 'start' : 'resize', '', nextColumns, nextRows);
  }
  const resize = new ResizeObserver(size);

  function draw() {
    scheduled = undefined;
    const {frame, columns: width, rows: total} = latest;
    let previous = !redraw && view?.screen.length === total + 2 ? view : undefined;
    redraw = false;
    revision = latest.revision;
    view = layout(frame, width, total, previous);
    const {screen, row, column, rows: height} = view;
    if (previous?.rows !== height) {
      previous = undefined;
      echo.style.flexBasis = height === total ? '' : 'calc(' + (total + 1 - height) + ' * var(--line))';
      canvas.resize(cell);
    }
    canvas.draw(view);
    if (screen[height] !== previous?.screen[height] || view.faces?.[height] !== previous?.faces?.[height]) {
      const runs = view.faces?.[height];
      if (!view.windows || !runs) mode.textContent = screen[height];
      else {
        mode.replaceChildren();
        for (let i = 0; i < runs.length; i += 3) {
          const span = document.createElement('span');
          const face = runs[i + 2];
          if (face === 'vertical-border') span.className = 'divider';
          else {
            span.textContent = screen[height].slice(runs[i], runs[i + 1]);
            span.style.width = cells(span.textContent) + 'ch';
            span.style.color = 'var(--' + face + '-text, var(--text))';
            span.style.backgroundColor = 'var(--' + face + ')';
          }
          mode.append(span);
        }
      }
    }
    if (hostError) {
      screen[height + 1] = hostError;
      echo.textContent = hostError;
    } else {
      for (let i = height + 1; i < screen.length; ++i)
        if (screen[i] !== previous?.screen[i] || view.faces[i] !== previous?.faces[i]) {
          drawEcho(echo, view);
          break;
        }
    }
    if (hover && !drag) refreshHover();
    // Point-only motion repositions a single cursor without repainting text.
    const line = row < height ? lines : echo;
    if (cursor.parentNode !== line) line.append(cursor);
    cursor.hidden = !!frame.cursorHidden || (line === echo && !!hostError);
    cursor.style.top = 'calc(' + (row < height ? row : row - height - 1) + ' * var(--line))';
    const text = screen[row];
    const glyph = /[^ -~]/u.test(text) && [...text][characterAt(text, column)];
    const left = column * cell.width + 'px';
    cursor.style.left = left;
    cursor.style.width = (glyph ? Math.max(1, cells(glyph)) : 1) * cell.width + 'px';
    input.style.left = 'calc(var(--gutter) + ' + left + ')';
    input.style.top = row < height ? 'calc(' + row + ' * var(--line))' : 'auto';
    input.style.bottom = row < height ? 'auto' : 'calc(' + (screen.length - 1 - row) + ' * var(--line))';
    afterDraw?.({frame, view, cell, lines, input});
  }

  function stop(message, state) {
    if (stopped) return;
    stopped = true;
    cancelWindowDrag();
    schedule();
    cancelAnimationFrame(scheduled);
    cancelAnimationFrame(pendingWheel);
    cursor.remove();
    document.body.dataset.state = state;
    input.disabled = ctrl.disabled = meta.disabled = superKey.disabled = true;
    echo.textContent = message;
    resize.disconnect();
    canvas?.close();
    density?.removeEventListener('change', size);
    close?.();
  }

  function receive(data) {
    if (stopped) return;
    const {frame, error, fatal, kind, columns, rows} = data;
    if (fatal) return stop(error, 'failed');
    if (kind === 'help-echo') {
      if (data.id !== tooltip?.id) return;
      if (data.stale) tooltip.retry = true;
      else tooltip.title = data.title || '';
      if (scheduled === undefined && hover && !drag) refreshHover();
      return;
    }
    if (error) {
      hostError = error;
      if (latest) {cancelAnimationFrame(scheduled); draw();}
      else echo.textContent = error;
      return;
    }
    if (frame.quit) return stop(desktop ? 'Editor closed.' : 'Editor closed. Reload to restart.', 'closed');
    // A file read or decode can fail before the editor sees the command.
    // Keep the warning across idle repaints until new input or a new message.
    if (hostError && (frame.echo !== latest?.frame.echo ||
        !['timer', 'echo-keys', 'redisplay', 'resize'].includes(kind)))
      hostError = undefined;
    if (kind !== 'redisplay') schedule(frame);
    if (frame.font !== font) {
      font = frame.font;
      if (setGridFont(byId('editor'), font)) {
        cell = byId('measure').getBoundingClientRect();
        redraw = true;
        // A different family or weight can have identical metrics.
        canvas.redraw();
      } else hostError = 'Expected a fixed-width CSS font, e.g. 16px monospace';
    }
    if (frame.colors) {
      const style = byId('editor').style;
      for (const [face, color] of Object.entries(frame.colors)) {
        if (color) style.setProperty('--' + face, color);
        else style.removeProperty('--' + face);
      }
    }
    // Keep the displayed view for mouse events until the coalesced paint.
    if (frame.redraw) redraw = true;
    if (frame.colors || frame.redraw) canvas.redraw();
    if (frame.bell) mode.animate([{filter: 'invert(1)'}, {filter: 'none'}], 160);
    // Paint once per refresh, even during a burst of repeated keys.
    // Startup and resize establish new geometry.
    latest = {frame, columns, rows, revision: data.revision};
    if (kind === 'start' || kind === 'resize') {cancelAnimationFrame(scheduled); draw();}
    else scheduled ??= requestAnimationFrame(draw);
    if (kind === 'start') {
      document.body.dataset.state = 'ready';
      if (!help.open) input.focus();
    }
  }

  byId('keys').onclick = () => help.showModal();
  byId('dismiss').onclick = () => help.close();
  help.onclose = () => input.focus();

  byId('viewport').addEventListener('wheel', event => {
    if (!view || input.disabled || event.ctrlKey || event.metaKey || !event.deltaY) return;
    event.preventDefault();
    wheel += event.deltaY * (event.deltaMode === 1 ? 1 : event.deltaMode === 2 ? rows : 1 / cell.height);
    // Dispatch the first whole line immediately. Coalesce any remaining
    // deltas until the next refresh, retaining fractional trackpad motion.
    if (pendingWheel !== undefined || !Math.trunc(wheel)) return;
    flushWheel();
    pendingWheel = requestAnimationFrame(() => {
      pendingWheel = undefined;
      flushWheel();
    });
  }, {passive: false});

  let drag, middle, right, hover, tooltip, nextId = 0;
  const touches = new Map();
  function pointerCell(event) {
    const box = lines.getBoundingClientRect();
    const y = event.clientY - box.top;
    // The bottom mode line is a separate DOM row. The viewport above
    // it can have a fractional strip left over below the last full cell.
    const row = y >= box.height ? view.rows + Number(event.clientY >= mode.getBoundingClientRect().bottom) :
      y >= view.rows * cell.height && !drag ? -1 : Math.floor(y / cell.height);
    return [(event.clientX - box.left) / cell.width, row];
  }
  function refreshHover(moved = false) {
    showTarget(windowTarget(view, ...hover) ?? bufferTarget(view, ...hover), moved);
  }
  function showTarget(target, moved) {
    const hit = !drag && target?.highlight;
    const control = !hit && target?.axis ? target.axis + '-resize' : target ? 'pointer' : '';
    const shape = target?.cursor ?? control;
    if (lines.style.cursor !== shape) lines.style.cursor = mode.style.cursor = shape;
    // Pointer and mouse-face are immediate. Ask for Lisp help only after
    // resting on a glyph. A redraw under a stationary pointer can clear
    // old help, but should never start a new callback by itself.
    const location = !drag && target?.help;
    // Mode lines and inactive windows can arrive as new objects on
    // every frame. Keep an existing dwell at the same location, but never
    // reuse a completed reply when the underlying help may have changed.
    const pending = tooltip && tooltip.location === location && tooltip.title === undefined;
    if (pending && tooltip.timer !== undefined) tooltip.runs = target.runs;
    if (tooltip && (tooltip.retry || tooltip.location !== location || tooltip.runs !== target?.runs)) {
      clearTimeout(tooltip.timer);
      tooltip = undefined;
    }
    if (location && !tooltip && (moved || pending)) {
      const id = ++nextId;
      tooltip = {id, location, runs: target.runs, timer: setTimeout(() => {
        tooltip.timer = undefined;
        send('help-echo', {id, location, revision});
      }, 120)};
    }
    const title = drag ? '' : target?.title ?? tooltip?.title ?? '';
    if (lines.title !== title) lines.title = mode.title = title;
    if (!hit) return highlight.remove();
    const onMode = hit.row === view.rows;
    const parent = onMode ? mode : lines;
    if (highlight.parentNode !== parent) parent.append(highlight);
    highlight.style.left = hit.left * cell.width + 'px';
    highlight.style.width = hit.width * cell.width + 'px';
    highlight.style.top = (onMode ? 0 : hit.row * cell.height) + 'px';
  }
  function cancelWindowDrag() {
    hover = undefined;
    if (drag?.control) {
      const {element, id} = drag;
      drag = undefined;
      if (element.hasPointerCapture(id)) element.releasePointerCapture(id);
    }
    showTarget();
  }
  function touchPoint(event) {
    const [x, y] = pointerCell(event);
    return [event.pointerId, Math.floor(x), y].join(',');
  }
  // A canvas has no native text selection. Give the browser the clicked
  // window's text for the duration of a real drag, leaving the keyboard
  // and IME input empty. Only the browser can export the drag to PRIMARY.
  function selectWindow({win, position}, column, row) {
    const {x = 0, y = 0, rows: height = rows, raw, leftMargin, textColumns, tabWidth} = win;
    const style = selection.style;
    style.left = (x + leftMargin) * cell.width + 'px';
    style.top = y * cell.height + 'px';
    style.width = textColumns * cell.width + 'px';
    style.height = height * cell.height + 'px';
    style.tabSize = tabWidth;
    selection.value = raw.join('\n');
    // Fallback fonts need not advance by the canvas cell width. Align
    // both ends of a real drag before mouseup exports the native range.
    function offset(line, index) {
      let units = 0;
      for (let i = 0; i < line; ++i) units += raw[i].length + 1;
      return units + [...raw[line]].slice(0, index).join('').length;
    }
    const start = position(column, row, offset);
    return (column, row) => {
      const end = position(column, row, offset);
      if (start !== end) selection.setSelectionRange(Math.min(start, end), Math.max(start, end));
    };
  }
  function finishSelection() {
    selection.removeAttribute('style');
    selection.value = '';
    if (document.activeElement === selection) input.focus({preventScroll: true});
  }
  lines.onpointerdown = mode.onpointerdown = event => {
    const touch = event.pointerType === 'touch';
    if (!view || input.disabled || (!touch && !event.isPrimary)) return;
    hover = undefined;
    showTarget();
    if (touch) {
      if (event.currentTarget === mode) return;
      event.preventDefault();
      input.focus({preventScroll: true});
      lines.setPointerCapture(event.pointerId);
      const point = touchPoint(event);
      touches.set(event.pointerId, point);
      send('touchscreen-begin', point);
      return;
    }
    const cell = pointerCell(event);
    const control = windowTarget(view, ...cell);
    if (control) {
      if (event.shiftKey || event.altKey || event.metaKey || (event.ctrlKey && event.button !== 1)) return;
      // Keep the native mouseup for middle clicks so we can cancel its paste.
      if (event.button !== 1) event.preventDefault();
      input.focus({preventScroll: true});
      if (event.button > 2 || (control.axis === 'col' && event.button !== 0 && !event.ctrlKey)) return;
      const key = event.ctrlKey ? 'C-mouse-2' : 'mouse-' + (event.button + 1);
      const element = event.currentTarget;
      element.setPointerCapture(event.pointerId);
      drag = {id: event.pointerId, element, control, update: startWindowDrag(control, send, key)};
      showTarget(control);
      return;
    }
    const target = mouseTarget(view, ...cell);
    if (event.button === 2 && target && !event.shiftKey && !event.ctrlKey && !event.altKey && !event.metaKey) {
      event.preventDefault();
      input.focus({preventScroll: true});
      right = target.anchor;
      event.target.setPointerCapture(event.pointerId);
      return;
    }
    if (event.button === 1 && target) {
      middle = target.anchor;
      return;
    }
    if (event.button !== 0 || !target) {
      event.preventDefault();
      input.focus({preventScroll: true});
      return;
    }
    const update = startDrag(target, send);
    const select = event.pointerType === 'mouse' ? selectWindow(target, ...cell) : undefined;
    if (!select) event.preventDefault();
    event.target.setPointerCapture(event.pointerId);
    drag = {id: event.pointerId, update, select};
  };
  lines.onpointermove = mode.onpointermove = event => {
    if (touches.has(event.pointerId)) {
      const point = touchPoint(event);
      if (point !== touches.get(event.pointerId)) {
        touches.set(event.pointerId, point);
        send('touchscreen-update', [...touches.values()].join(';'));
      }
      return;
    }
    if (!view || input.disabled || event.pointerType === 'touch') return;
    if (event.buttons && !drag) return;
    hover = pointerCell(event);
    if (drag?.id === event.pointerId) drag.update(...hover);
    else if (!drag) refreshHover(true);
  };
  lines.onpointerleave = mode.onpointerleave = () => {
    hover = undefined;
    if (!drag) showTarget();
  };
  lines.onpointerup = mode.onpointerup = event => {
    if (touches.delete(event.pointerId)) {
      send('touchscreen-end', touchPoint(event));
      return;
    }
    if (event.button === 2 && right) {
      if (mouseTarget(view, ...pointerCell(event))?.anchor === right) send('mouse-3', right);
      right = undefined;
      return;
    }
    if (drag?.id !== event.pointerId) return;
    const cell = pointerCell(event);
    drag.select?.(...cell);
    drag.update(...cell, true);
    drag = undefined;
    hover = cell;
    refreshHover();
  };
  lines.onpointercancel = lines.onlostpointercapture =
  mode.onpointercancel = mode.onlostpointercapture = event => {
    // Capture is also lost after pointerup. Only cancel a live contact.
    const point = touches.get(event.pointerId);
    if (touches.delete(event.pointerId)) send('touchscreen-cancel', point);
    if (event.pointerType === 'mouse') right = undefined;
    if (drag?.id === event.pointerId) {
      if (drag.control) return cancelWindowDrag();
      drag = undefined;
      hover = undefined;
      showTarget();
      finishSelection();
    }
  };
  lines.oncontextmenu = mode.oncontextmenu = event => {
    if (view && event.button === 2 && !event.shiftKey && !event.ctrlKey && !event.altKey && !event.metaKey &&
        (windowTarget(view, ...pointerCell(event)) || mouseTarget(view, ...pointerCell(event)))) event.preventDefault();
  };
  // Chromium can paste PRIMARY into the focused input after a mode line
  // click. Cancel the mouse actions on controls, preserving text clicks.
  for (const element of [lines, mode]) {
    element.onmousedown = element.onmouseup = element.onauxclick = event => {
      if (view && event.button === 1 && windowTarget(view, ...pointerCell(event))) event.preventDefault();
    };
  }
  // Firefox copies the selection in mouseup's default action.
  selection.onclick = finishSelection;
  // On X11 the default action of a middle click in an editable area
  // delivers PRIMARY in a paste event. Never fall back to CLIPBOARD.
  selection.onpaste = event => {
    event.preventDefault();
    if (middle) {
      send('mouse-2', middle, columns, rows, clipboardText(event));
      middle = undefined;
    }
  };
  selection.onauxclick = event => {
    if (event.button !== 1) return;
    requestAnimationFrame(() => {
      if (middle) send('mouse-2', middle);
      middle = undefined;
      finishSelection();
    });
  };
  selection.onbeforeinput = event => event.preventDefault();
  echo.onclick = event => {
    if (!view || input.disabled || event.button !== 0 || event.altKey || event.ctrlKey ||
        event.metaKey || event.shiftKey) return;
    input.focus({preventScroll: true});
    if (view.row < view.rows) send('echo-area');
  };

  // Some reserved chords never reach a web page. Generate the same event
  // from ordinary keys, with no keyboard capture outside the editor.
  let prefix;
  function arm(name) {
    prefix = name;
    ctrl.setAttribute('aria-pressed', String(prefix === 'Ctrl'));
    meta.setAttribute('aria-pressed', String(prefix === 'Meta'));
    superKey.setAttribute('aria-pressed', String(prefix === 'Super'));
  }
  ctrl.onclick = () => {arm('Ctrl'); input.focus();};
  meta.onclick = () => {arm('Meta'); input.focus();};
  superKey.onclick = () => {arm('Super'); input.focus();};
  input.onblur = () => arm();
  function sendInputKey(event, keyEvent = event) {
    const key = browserKey(keyEvent, prefix);
    if (!key) return;
    event.preventDefault();
    if (!prefix || key !== 'escape') send('key', key);
    if (prefix) arm();
  }
  input.onkeydown = event => {
    if (!event.cancelable || event.isComposing || document.activeElement !== input) return;
    if (event.key === 'F2' && prefix !== 'Super' && !event.ctrlKey && !event.altKey && !event.metaKey) {
      event.preventDefault();
      if (!event.repeat) arm(prefix === 'Ctrl' ? 'Meta' : prefix ? undefined : 'Ctrl');
      return;
    }
    sendInputKey(event);
  };
  function clipboardText(event) {
    return event.clipboardData?.getData('text/plain').replace(/\r\n?/gu, '\n') ?? '';
  }
  input.onpaste = event => {
    if (!event.clipboardData) return;
    event.preventDefault();
    arm();
    send('text', clipboardText(event));
  };
  input.addEventListener('compositionstart', () => {arm(); input.classList.add('composing');});
  input.addEventListener('compositionend', event => {
    input.classList.remove('composing');
    input.value = '';
    if (event.data) send('text', event.data);
  });
  input.onbeforeinput = event => {
    if (event.isComposing) return;
    // Virtual keyboards may send an editing action without a keydown.
    const key = {deleteContentBackward: 'Backspace', deleteContentForward: 'Delete', insertLineBreak: 'Enter'}[event.inputType];
    if (key) sendInputKey(event, {key});
  };
  input.oninput = event => {
    if (event.isComposing) return;
    const text = input.value;
    input.value = '';
    if (text && !event.inputType?.includes('Composition')) {
      if (prefix && [...text].length === 1) send('key', browserKey({key: text}, prefix));
      else send('text', text);
      if (prefix) arm();
    }
  };

  if (canvas) {
    resize.observe(lines);
    resize.observe(byId('measure'));
    size();
  } else stop('Canvas 2D text rendering is unavailable in this browser.', 'failed');
  return {send, receive, stop};
}
