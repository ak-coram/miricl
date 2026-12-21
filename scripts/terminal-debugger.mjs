// Text frontend for the same stop handles used by browser applications.
import {diagnosticUI} from '../repl/repl-diagnostics.mjs';

const help = `Commands and restart names accept unique prefixes.
Other input is evaluated in the selected frame.
  UP, U                 Move to a more recent frame
  DOWN, D               Move to the caller
  BOTTOM, B             Select the oldest inspectable frame
  FRAME n, F n          Select an inspectable frame by its backtrace number
  BACKTRACE [n]         Show up to n frames starting at the selected frame
  BT, DETAILS           Show the full backtrace
  PRINT, P, SOURCE      Show the selected frame or its source
  LIST-LOCALS, L        Show local bindings
  EVAL form             Evaluate even if the form looks like a command
  ERROR, E              Redisplay the condition and restarts
  RESTART, RESTARTS     List available restarts
  [RESTART] name/number [list-form]   Invoke a restart with optional arguments
  STEP, NEXT, OUT (S, N, O), STOP    Step into, over, out or resume execution
  SESSIONS, SESSION n   List paused threads or select a session
  TOPLEVEL, TOP, ABORT  Return to the REPL
`;
const commands = [
  'help', 'up', 'down', 'bottom', 'frame', 'backtrace', 'print', 'source',
  'list-locals', 'eval', 'error', 'restart', 'restarts', 'step', 'next', 'out',
  'stop', 'sessions', 'session', 'toplevel', 'top', 'abort',
];
const aliases = new Map(Object.entries({
  '?': 'help', h: 'help', u: 'up', d: 'down', b: 'bottom', f: 'frame',
  l: 'list-locals', p: 'print', e: 'error', s: 'step', n: 'next', o: 'out',
  bt: 'details', details: 'details', locals: 'list-locals', into: 'step',
  over: 'next', resume: 'stop', threads: 'sessions',
}));

// Keep the source after the command intact for the selected frame's reader.
function splitCommand(text) {
  const [, word, argument = ''] = /^(\S+)(?:\s+([\s\S]*))?$/u.exec(text);
  return [word.toLowerCase(), argument];
}

function lookup(word, restarts, restartOnly = false) {
  if (/^\d+$/u.test(word)) {
    const restart = restarts.find(item => item.id === Number(word));
    if (!restart) throw new Error('No restart with that number.');
    return restart;
  }
  const bare = word.replace(/^[\w.-]*:{1,2}(?=[^:]+$)/u, '');
  if (!restartOnly) {
    if (aliases.has(bare)) return aliases.get(bare);
    if (commands.includes(bare)) return bare;
  }
  const exact = [], partial = restartOnly ? [] : commands.filter(name => name.startsWith(bare));
  for (const restart of restarts) {
    // The host transports printed symbols, including package prefixes.
    const full = restart.name.toLowerCase();
    const name = full.slice(full.lastIndexOf(':') + 1).replace(/^\|(.*)\|$/u, '$1');
    if (name === 'nil') continue;
    if (full === word || name === bare) exact.push(restart);
    else if (name.startsWith(bare) || full.startsWith(word)) partial.push(restart);
  }
  const matches = exact.length ? exact : partial;
  if (matches.length > 1) throw new Error('Ambiguous command or restart. Use a longer name or a restart number.');
  if (restartOnly && !matches.length) throw new Error('No restart with that name.');
  return matches[0];
}

export class TerminalDebugger {
  constructor({write = text => process.stdout.write(text), onReady = () => {}, fullTrace = false} = {}) {
    this.write = write;
    this.onReady = onReady;
    this.fullTrace = fullTrace;
    this.sessions = new Map();
    this.waiting = new Set();
    this.frameIds = new Map();
  }

  get active() { return this.sessions.get(this.selected); }
  get ready() { return !!this.active && this.waiting.has(this.selected); }
  prompt() {
    const stop = this.active;
    if (!stop) return '';
    if (this.framePrompt === stop.sessionId) return 'Frame number: ';
    const frame = this.frameIds.get(stop.sessionId) ?? '?';
    return stop.level > 1 ? `${frame}[${stop.level}] ` : `${frame}] `;
  }

  handle(event) {
    if (event.type === 'closed') {
      this.write(`[Debugger session ${event.sessionId} exited]\n`);
      this.sessions.delete(event.sessionId);
      this.waiting.delete(event.sessionId);
      this.frameIds.delete(event.sessionId);
      if (this.framePrompt === event.sessionId) this.framePrompt = undefined;
      if (this.selected === event.sessionId)
        this.selected = this.sessions.has(event.parentSessionId) ? event.parentSessionId : this.sessions.keys().next().value;
      this.onReady();
      return;
    }
    const stop = event.stop;
    const first = !this.sessions.has(stop.sessionId);
    this.sessions.set(stop.sessionId, stop);
    this.waiting.add(stop.sessionId);
    if (this.selected === undefined || stop.parentSessionId === this.selected) this.selected = stop.sessionId;
    if (!stop.frames.some(frame => frame.inspectable && frame.id === this.frameIds.get(stop.sessionId)))
      this.frameIds.set(stop.sessionId, stop.frames.find(frame => frame.inspectable)?.id);
    if (first) {
      const type = stop.condition?.type ? ' on ' + diagnosticUI.escape(stop.condition.type) : '';
      this.write(`\ndebugger invoked${type} in thread ${diagnosticUI.escape(stop.threadName)} (#${stop.threadId}), level ${stop.level}, session ${stop.sessionId}\n`);
      this.showError(stop);
      this.write('Type HELP for debugger help, or TOPLEVEL to return to the REPL.\n\n');
    } else if (stop.result) {
      this.write(stop.result.output);
      this.write(stop.result.error ? `Error: ${diagnosticUI.escape(stop.result.error)}\n` :
        stop.result.values.map(value => `${diagnosticUI.escape(value)}\n`).join(''));
    }
    if (this.selected !== stop.sessionId)
      this.write(`Session ${stop.sessionId} is waiting. Use "session ${stop.sessionId}" to select it.\n`);
    else if (first) this.showFrame();
    this.onReady();
  }

  restarts(stop) {
    if (!stop.restarts.length) return 'No restarts are available.\n';
    return 'restarts (invokable by number or by name):\n' + stop.restarts.map(restart =>
      `  ${String(restart.id).padStart(2)}: [${diagnosticUI.escape(restart.name)}] ${diagnosticUI.escape(restart.description)}\n`).join('');
  }

  showError(stop) {
    this.write(stop.diagnostic ? diagnosticUI.format(stop.diagnostic, this.fullTrace && 'all', stop.backtrace) + '\n' :
      `${diagnosticUI.escape(stop.condition.type)}: ${diagnosticUI.escape(stop.condition.message)}\n${diagnosticUI.trace(stop.backtrace)}`);
    this.write(this.restarts(stop));
  }

  showFrame(sourceOnly = false) {
    const stop = this.active;
    const frame = stop.frames.find(frame => frame.id === this.frameIds.get(stop.sessionId));
    if (frame) {
      if (!sourceOnly) this.write(`  ${String(frame.id).padStart(2)}: ${diagnosticUI.escape(frame.name)}\n`);
      this.write(`      source: ${diagnosticUI.escape(frame.form)}\n`);
      const location = diagnosticUI.text(stop.diagnostic, {frame});
      if (location) this.write(location + '\n');
    }
  }

  backtrace(stop, argument, full) {
    if (full && !argument) {
      this.write(stop.diagnostic ? diagnosticUI.text(stop.diagnostic, {details: 'all', backtrace: stop.backtrace}) + '\n' :
        diagnosticUI.trace(stop.backtrace));
      return;
    }
    if (argument && !/^\d+$/u.test(argument)) throw new Error('Use BACKTRACE [n] with a nonnegative frame count.');
    const count = argument ? Number(argument) : Infinity;
    const id = this.frameIds.get(stop.sessionId);
    if (!stop.diagnostic?.frames?.length && stop.backtrace) {
      const lines = stop.backtrace.trimEnd().split('\n');
      const start = Math.max(0, lines.findIndex(line => line.trimStart().startsWith(id + ':')));
      this.write(diagnosticUI.trace(lines.slice(start, start + count).join('\n')) + '\n');
      return;
    }
    const frames = stop.diagnostic?.frames?.length ? stop.diagnostic.frames : stop.frames;
    const start = Math.max(0, frames.findIndex(frame => frame.id === id));
    this.write(diagnosticUI.text({frames: frames.slice(start, start + count)}, {details: 'all'}) + '\n');
  }

  async command(line) {
    const stop = this.active;
    if (!stop) throw new Error('No debugger session is selected.');
    const text = line.trim();
    if (!text) return;
    const selecting = this.framePrompt === stop.sessionId;
    this.framePrompt = undefined;
    // EOF and interrupts send ABORT even when prompting for a frame.
    const [word, argument] = selecting && !/^abort$/iu.test(text) ? ['frame', text] : splitCommand(text);
    const frameId = this.frameIds.get(stop.sessionId);
    const send = action => { this.waiting.delete(stop.sessionId); return action(); };
    try {
      const command = lookup(word, stop.restarts);
      if (command === 'restart' || typeof command === 'object') {
        if (command === 'restart' && !argument) {this.write(this.restarts(stop)); return;}
        const [name, argumentsSource] = command === 'restart' ? splitCommand(argument) : [word, argument];
        const restart = command === 'restart' ? lookup(name, stop.restarts, true) : command;
        return await send(() => stop.invokeRestart(restart.id, {argumentsSource, frameId}));
      }
      switch (command) {
        case 'help': this.write(help); return;
        case 'backtrace': case 'details': this.backtrace(stop, argument, command === 'details'); return;
        case 'print': case 'source': this.showFrame(command === 'source'); return;
        case 'error': this.showError(stop); return;
        case 'restarts': this.write(this.restarts(stop)); return;
        case 'sessions':
          for (const session of this.sessions.values()) this.write(
            `${session.sessionId === this.selected ? '*' : ' '} ${String(session.sessionId).padStart(2)}: ${diagnosticUI.escape(session.threadName)} (#${session.threadId}), level ${session.level}\n`);
          return;
        case 'session': {
          const id = Number(argument);
          if (!/^\d+$/.test(argument) || !this.sessions.has(id)) throw new Error('Unknown debugger session.');
          this.selected = id; this.showFrame(); return;
        }
        case 'frame': case 'up': case 'down': case 'bottom': {
          if (command === 'frame' && !argument) {this.framePrompt = stop.sessionId; return;}
          const frames = stop.frames.filter(frame => frame.inspectable);
          const current = frames.findIndex(frame => frame.id === frameId);
          let selected;
          if (command === 'frame') selected = /^\d+$/u.test(argument) && frames.find(frame => frame.id === Number(argument));
          else if (command === 'bottom') selected = frames.at(-1);
          else selected = frames[current + (command === 'up' ? -1 : 1)];
          if (!selected) {
            if (command === 'up') throw new Error('Already at the most recent inspectable frame.');
            if (command === 'down') throw new Error('Already at the oldest inspectable frame.');
            throw new Error('Choose an inspectable interpreter frame from the backtrace.');
          }
          this.frameIds.set(stop.sessionId, selected.id); this.showFrame(); return;
        }
        case 'list-locals':
          for (const {name, value} of await stop.locals(frameId))
            this.write(`      ${diagnosticUI.escape(name)} = ${diagnosticUI.escape(value)}\n`);
          return;
        case 'eval': return await send(() => stop.evaluate(frameId, argument));
        case 'step': return await send(() => stop.step('into'));
        case 'next': return await send(() => stop.step('over'));
        case 'out': return await send(() => stop.step('out'));
        case 'stop': return await send(() => stop.resume());
        case 'top': case 'toplevel': case 'abort': return await send(() => stop.abort());
        default: return await send(() => stop.evaluate(frameId, text));
      }
    } catch (error) {
      // A failed evaluation reports its error on the new stop. Only a
      // command rejected before transport leaves the same stop usable.
      if (this.sessions.get(stop.sessionId)?.stopId === stop.stopId) {
        this.write(`Error: ${diagnosticUI.escape(error.message)}\n`);
        this.waiting.add(stop.sessionId);
      }
    }
  }
}
