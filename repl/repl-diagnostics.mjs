// Detached reports only. A matching editor revision can supply text or
// navigation, never a pathname lookup, a restart or an inspectable frame.
function diagnosticText(text) {
  return String(text).replace(/[\x00-\x1f\x7f-\x9f\u061c\u200e\u200f\u2028-\u202e\u2066-\u2069]/gu,
    char => '\\u' + char.charCodeAt(0).toString(16).padStart(4, '0'));
}

function diagnosticTrace(text) {
  return String(text ?? '').split('\n').map(diagnosticText).join('\n');
}

function sourceLabel(site) {
  const where = site?.source ? diagnosticText(site.source) : '';
  return where && site.line ? where + ':' + diagnosticText(site.line) +
    (site.column ? ':' + diagnosticText(site.column) : '') : where;
}

function sourceExcerpt(site) {
  if (!site?.excerpt || typeof site.excerpt !== 'string') return;
  const number = diagnosticText(site.line ?? ''), gutter = number + ' | ';
  let text = '', left, right, width = 0, from, to;
  let offset = site.excerptStart;
  for (const char of site.excerpt) {
    if (offset === site.start && Number.isSafeInteger(offset)) {left = text.length; from = width;}
    const piece = char === '\t' ? ' '.repeat(2 - (width || 0) % 2) : diagnosticText(char);
    text += piece;
    // Display cells differ from decoded characters and UTF-16 indices.
    // Conservatively omit a terminal caret for ambiguous glyph clusters.
    if (piece !== char || /^[ -~]$/u.test(char)) width += piece.length;
    else if (/^[\u0300-\u036f]$/u.test(char)) { /* nonspacing accent */ }
    else if (/^[\p{Emoji_Modifier}\p{Regional_Indicator}]$/u.test(char)) width = NaN;
    else if (/^[\uff61-\uff9f]$/u.test(char)) width++;
    else if (/^[\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}\p{Emoji_Presentation}]$/u.test(char)) width += 2;
    else width = NaN;
    if (++offset === site.end) {right = text.length; to = width;}
  }
  if (left === undefined || !(site.end > site.start)) return {text: gutter + text};
  return {text: gutter + text, left: gutter.length + left, right: gutter.length + (right ?? text.length),
    caret: Number.isFinite(from + (to ?? width))
      ? ' '.repeat(number.length) + ' | ' + ' '.repeat(from) + '^'.repeat(Math.max(1, (to ?? width) - from)) : undefined};
}

function items(value) {
  return Array.isArray(value) ? value : [];
}

function sameSite(a, b) {
  return a?.start != null && a.start === b?.start && a.end === b.end &&
    a.source === b.source && a.revision === b.revision;
}

function expansionLabel(steps) {
  const names = [];
  let previous;
  for (const {operator} of steps) {
    const name = diagnosticText(operator ?? '…');
    if (name !== previous) names.push(name);
    else if (names.at(-1) !== '…') names.push('…');
    previous = name;
  }
  if (names.length > 5) names.splice(2, names.length - 4, '…');
  return names.join(' → ');
}

// Each line has text, an optional link into the current input and, for an
// excerpt, a marked UTF-16 range. A terminal uses a separate caret line.
function reportLines(record, {details = false, backtrace = '', editor, frame, history, omitHeading} = {}) {
  const lines = [];
  // Clojure history keeps names and coordinates. Source and previews,
  // including ex-data, are only for the current evaluation's live view.
  const locationsOnly = history && record?.language === 'clojure';
  const hideValues = locationsOnly || record?.hideValues;
  const line = text => lines.push({text});
  const location = (site, prefix = '', suffix = '', excerpt = false) => {
    const live = history ? undefined : editor?.lookup(site);
    const label = sourceLabel(site);
    if (site?.kind === 'definition' || site?.role === 'definition') prefix += 'definition ';
    if (editor && !history && !live && site?.revision != null) suffix += ' [historical]';
    if (label || prefix || suffix) lines.push({text: prefix + label + suffix, label, start: prefix.length, live});
    if (excerpt && !record?.hideExcerpts && !locationsOnly) {
      const code = sourceExcerpt(site?.excerpt ? site : live?.excerpt());
      if (code) lines.push(code);
    }
  };
  const expansion = steps => {
    if (!items(steps).length) return;
    line('  = expanding ' + expansionLabel(steps));
    if (hideValues) return;
    const last = steps.at(-1);
    const output = last.status !== 'failed' && last.output;
    if (output) line('  = ' + diagnosticText(last.operator ?? 'macro') + ' produced ' + diagnosticText(output));
    else if (last.input)
      line((steps.length > 1 ? '  = generated call  ' : '  = macro call  ') + diagnosticText(last.input));
  };
  const inlined = (site, prefix) => {
    if (items(site?.inline).length) line(prefix + 'inlined ' + expansionLabel(site.inline));
  };
  if (frame) {
    location(frame.site, '', '', true);
    expansion(frame.expansion ?? frame.site?.expansion);
    inlined(frame.site, '  = ');
    return lines;
  }
  const visible = frames => record.language === 'clojure' && details !== 'all'
    ? frames.filter(item => item.role !== 'helper') : frames;
  const frames = items(record.frames);
  const trace = visible(frames);
  if (!details) {
    if (!omitHeading)
      line(diagnosticText(record.severity) + ' [' + diagnosticText(record.kind) + ']  ' + diagnosticText(record.message));
    // Keep the first two relevant calls in the short view, sharing the
    // primary and related locations. The full view keeps every frame ID.
    const calls = trace.filter(item => item.role === 'user' ||
      (item.site && item.role !== 'helper' && item.name !== '<anonymous>')).slice(0, 2);
    const subject = sameSite(calls[0]?.site, record.primary) && calls.shift();
    const context = [record.phase, record.operation !== record.phase && record.operation, record.namespace,
      record.definition, subject && subject.name !== record.definition && 'in ' + subject.name]
      .filter(Boolean).map(diagnosticText).join(' · ');
    if (record.primary) location(record.primary, '  --> ', context ? '  (' + context + ')' : '', true);
    else if (context) line('  = ' + context);
    if (!hideValues && record.form && record.primary?.start == null)
      line('  = form  ' + diagnosticText(record.form));
    const path = record.path ?? record.context;
    if (path) line('  = ' + diagnosticText(path));
    expansion(record.expansion);
    inlined(record.primary, '  = ');
    for (const related of items(record.related)) {
      const site = related.site ?? related;
      const caller = sameSite(calls[0]?.site, site) && calls.shift();
      const label = diagnosticText(related.label ?? related.role ?? 'related');
      location(site, '  = ' + label + (caller ? ' ' + diagnosticText(caller.name) : '') + '  ');
    }
    for (const field of ['notes', 'help']) {
      const value = record[field];
      for (const note of typeof value === 'string' ? [value] : items(value))
        line((field === 'help' ? '  = help  ' : '  = ') + diagnosticText(note));
    }
    for (const [index, call] of calls.entries())
      location(call.site, (subject || index ? '  called from ' : '  in ') + diagnosticText(call.name) + (call.site ? '  ' : ''));
    if (record.truncated) line('  … diagnostic truncated');
  } else {
    if (record.condition) line('  condition  ' + diagnosticText(record.condition));
    if (record.formNumber != null) line('  top-level form  ' + diagnosticText(record.formNumber));
    if (!locationsOnly)
      for (const field of ['name', 'operator', 'reason', 'expected', 'actual', 'data'])
        if (record[field] != null && !(hideValues && (field === 'actual' || field === 'data')))
          line('  ' + field + '  ' + diagnosticText(record[field]));
    for (const step of items(record.expansion)) {
      const name = diagnosticText(step.operator ?? '…');
      location(step.site, '  ' + name + (step.status ? ' (' + diagnosticText(step.status) + ')' : '') + (step.site ? '  ' : ''));
      if (!hideValues && step.input) line('    ' + diagnosticText(step.input));
      if (!hideValues && step.output) line('    → ' + diagnosticText(step.output));
      if (step.definition?.source) location(step.definition, '    defined at ');
    }
    function stack(entries) {
      for (const item of entries) {
        const id = item.id === undefined ? '…' : diagnosticText(item.id);
        const arity = item.arity ?? item.site?.arity;
        const name = diagnosticText(item.name ?? '…') + (arity == null ? '' : ' [arity ' + diagnosticText(arity) + ']');
        location(item.site, '  ' + id.padStart(2) + ': ' + name + (item.site?.source ? '  ' : ''));
        const steps = item.expansion ?? item.site?.expansion;
        if (items(steps).length) line('      expanding ' + expansionLabel(steps));
        inlined(item.site, '      ');
      }
    }
    stack(trace);
    if (!frames.length && backtrace && !locationsOnly)
      for (const part of backtrace.trimEnd().split('\n')) line(diagnosticText(part));
    for (const cause of items(record.causes)) {
      line('  caused by [' + diagnosticText(cause.kind) + ']  ' + diagnosticText(cause.message));
      if (!hideValues && cause.data) line('    data  ' + diagnosticText(cause.data));
      stack(visible(items(cause.frames)));
    }
  }
  return lines;
}

function reportText(record, options) {
  return reportLines(record, options).flatMap(({text, caret}) => caret ? [text, caret] : [text]).join('\n');
}

function renderReport(node, record, options) {
  const lines = reportLines(record, options);
  node.replaceChildren();
  for (const [index, {text, left, right, live, label, start}] of lines.entries()) {
    if (index) node.append('\n');
    if (live && label) {
      const link = document.createElement('button');
      link.type = 'button'; link.className = 'diagnostic-link'; link.textContent = label;
      link.title = 'Select this range in the input';
      live.attach(link);
      node.append(text.slice(0, start), link, text.slice(start + label.length));
    } else if (left !== undefined) {
      const mark = document.createElement('mark');
      mark.textContent = text.slice(left, right);
      node.append(text.slice(0, left), mark, text.slice(right));
    } else node.append(text);
  }
  return lines.length > 0;
}

function characterCount(text) {
  let count = 0;
  for (const _ of text) count++;
  return count;
}

// Lisp offsets count decoded characters. The browser's textarea uses
// UTF-16. Keep a sparse index for the current revision, never its source.
function codeUnit(text, position, checkpoints) {
  const stride = 256;
  const block = Math.min(Math.floor(position / stride), checkpoints.length - 1);
  let index = checkpoints[block];
  for (let offset = block * stride; offset < position;) {
    if (index >= text.length) return;
    index += text.codePointAt(index) > 0xffff ? 2 : 1;
    if (++offset % stride === 0) checkpoints.push(index);
  }
  return index;
}

function liveExcerpt(text, site, left) {
  let start = left;
  while (start > 0 && start > left - 100 && text[start - 1] !== '\n') start--;
  if (start && text.codePointAt(start - 1) > 0xffff) start--;
  let end = left;
  while (end < text.length && end < left + 180 && text[end] !== '\n')
    end += text.codePointAt(end) > 0xffff ? 2 : 1;
  return {...site, excerptStart: site.start - characterCount(text.slice(start, left)),
    excerpt: text.slice(start, end)};
}

function worksheetEditor(input, examples, defaultFile) {
  let revision = 0, current;
  function invalidate() {
    if (!current) return;
    current = undefined;
    for (const link of input.ownerDocument.querySelectorAll('button.diagnostic-link'))
      link.replaceWith(link.textContent + ' [historical]');
  }
  input.addEventListener('input', invalidate);
  return {
    invalidate,
    begin(text, selection, replay) {
      const source = replay ? text : input.value;
      if (replay || source.length !== current?.length) invalidate();
      if (!current) {
        revision++;
        const file = examples.find(example => example.code === source)?.file ?? defaultFile ?? `<repl-${revision}>`;
        if (replay) return {file, revision, start: 0, line: 1, column: 1};
        current = {file, length: source.length, checkpoints: [0]};
      }
      let start = 0, line = 1, column = 1;
      if (selection) for (const char of source.slice(0, input.selectionStart)) {
        start++;
        if (char === '\n') {line++; column = 1;} else column++;
      }
      return {file: current.file, revision, start, line, column};
    },
    lookup(site) {
      if (!site || !current || site.revision !== revision || site.source !== current.file ||
          !Number.isSafeInteger(site.start) || !Number.isSafeInteger(site.end) ||
          site.start < 0 || site.end <= site.start || site.end > current.length) return;
      const version = current;
      const left = codeUnit(input.value, site.start, current.checkpoints);
      const right = codeUnit(input.value, site.end, current.checkpoints);
      if (right === undefined) return;
      return {
        attach(button) {
          button.onclick = () => {
            if (version !== current) return;
            input.focus();
            input.setSelectionRange(left, right);
          };
        },
        excerpt() {return liveExcerpt(input.value, site, left);},
      };
    },
  };
}

export const diagnosticUI = {
  editor: worksheetEditor, render: renderReport, text: reportText, escape: diagnosticText, trace: diagnosticTrace,
  format(record, details = false, backtrace = '') {
    return [reportText(record), details && reportText(record, {details, backtrace})].filter(Boolean).join('\n');
  },
};
