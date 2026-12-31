// Loaded with the portable adapter. Only the Node host can start children.
// The mount maps default-directory. Programs and argv refer to the real host
// and the child has the user's permissions, independent of that mount.

// Undefined disables the service, null lets standalone miriel use Node
// defaults. A detached preload must not put build host state in the snapshot.
export function processEnvironment(directory) {
  const host = globalThis.process;
  if (directory === false || !host?.getBuiltinModule) return undefined;
  if (typeof directory !== 'function') return null;
  const entries = [];
  for (const name of ['PATH', 'SHELL', 'TERM', 'TZ', 'USER', 'LOGNAME', 'LANG', 'LC_ALL', 'LC_COLLATE', 'LC_TIME']) {
    const value = host.env[name];
    if (value !== undefined) entries.push(name + '=' + value);
  }
  let user;
  try {user = host.getBuiltinModule('node:os').userInfo().username;}
  catch { /* A container may have a numeric UID with no account entry. */ }
  return {entries, separator: host.getBuiltinModule('node:path').delimiter,
    login: user ?? 'unknown', fullName: host.env.NAME ?? 'unknown',
    uid: host.geteuid?.() ?? -1, realUid: host.getuid?.() ?? -1,
    gid: host.getegid?.() ?? -1, realGid: host.getgid?.() ?? -1};
}

function childEnvironment(entries, cwd) {
  if (!entries) return undefined;
  const env = Object.create(null);
  // The first entry wins, including a bare name that removes the variable.
  for (let i = entries.length - 1; i >= 0; --i) {
    const entry = entries[i], split = entry.indexOf('=');
    if (split < 0) delete env[entry];
    else env[entry.slice(0, split)] = entry.slice(split + 1);
  }
  if (env.PWD !== undefined) env.PWD = cwd;
  return env;
}

function findProgram(fs, path, cwd, program, paths, suffixes) {
  if (!paths) return program;
  // Emacs searches exec-path independently of the child's PATH.
  if (path.basename(program) !== program) paths = [''];
  for (const dir of paths) {
    for (const suffix of suffixes.length ? suffixes : ['']) {
      const file = path.resolve(cwd, dir, program + suffix);
      try {
        fs.accessSync(file, fs.constants.X_OK);
        if (fs.statSync(file).isFile()) return file;
      } catch (error) {
        if (!['ENOENT', 'ENOTDIR', 'EACCES'].includes(error.code)) throw error;
      }
    }
  }
}

function prepare(directory, name, program, environment, paths, suffixes) {
  const builtin = globalThis.process?.getBuiltinModule;
  if (!builtin || directory === false) throw Error('Process execution is unavailable in this session.');
  const fs = builtin('node:fs'), path = builtin('node:path');
  let cwd;
  try {
    if (typeof directory === 'function') cwd = directory(name);
    else {
      const root = fs.realpathSync(directory);
      cwd = fs.realpathSync(path.resolve(root, name.replace(/^\//u, '')));
      const relative = path.relative(root, cwd);
      if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative))
        throw Error('Working directory is outside the selected directory.');
    }
    if (!fs.statSync(cwd).isDirectory()) throw Error('Expected a working directory.');
  } catch (error) {
    return {directoryError: error.message, code: error.code};
  }

  try {
    const executable = findProgram(fs, path, cwd, program, paths, suffixes);
    if (executable === undefined) return {programError: 'Executable not found', code: 'ENOENT'};
    return {builtin, fs, path, executable, cwd, env: childEnvironment(environment, cwd)};
  } catch (error) {
    return {programError: error.message, code: error.code};
  }
}

function spawn(command, args, stdio) {
  const {builtin, executable, cwd, env} = command;
  let child;
  try {
    // Give each POSIX child its own process group so deleting a process
    // also terminates its pipeline, without signalling the editor.
    child = builtin('node:child_process').spawn(executable, args, {
      cwd, env, shell: false, stdio, detached: globalThis.process.platform !== 'win32',
    });
  } catch (error) {
    return {programError: error.message, code: error.code};
  }
  // Node also emits an error on the next tick for a failed spawn or
  // signal. Report the failure to the caller of spawn or kill immediately.
  child.on('error', () => {});
  if (!child.pid) {
    for (const stream of child.stdio ?? []) stream?.destroy();
    const {fs, path} = command;
    const paths = path.basename(executable) === executable
      ? (globalThis.process.env.PATH ?? '').split(path.delimiter) : [''];
    const found = paths.some(dir => fs.existsSync(path.resolve(cwd, dir, executable)));
    return {programError: 'Cannot execute program', code: found ? undefined : 'ENOENT'};
  }
  return child;
}

export function runProcess(directory, name, program, args, capture, merge, environment, paths, suffixes, input, background) {
  const command = prepare(directory, name, program, environment, paths, suffixes);
  if (!command.builtin) return command;
  const {builtin, fs, path, executable, cwd, env} = command;

  // Give both streams the same open file so their writes stay ordered. No
  // shell, no pipe buffer limit, and no output file at all when discarded.
  // Like Emacs, use a seekable input file so a child can ignore even a
  // large region without causing a broken pipe in the parent.
  const temp = (capture || input) && fs.mkdtempDisposableSync(path.join(builtin('node:os').tmpdir(), 'miriel-'));
  try {
    const file = capture && path.join(temp.path, 'output');
    let child, stdin = 'ignore', out = 'ignore';
    try {
      if (input) {
        const source = path.join(temp.path, 'input');
        fs.writeFileSync(source, input, {flag: 'wx', mode: 0o600});
        stdin = fs.openSync(source, 'r');
      }
      if (background) {
        // Destination 0 has no process object or callbacks. The child
        // owns its copy of the input fd and may outlive this session.
        child = spawn(command, args, [stdin, 'ignore', 'ignore']);
        if (!child.pid) return child;
        child.unref();
        return {status: null, output: ''};
      }
      if (capture) out = fs.openSync(file, 'wx', 0o600);
      child = builtin('node:child_process').spawnSync(executable, args, {
        cwd, env, shell: false, stdio: [stdin, out, merge ? out : 'ignore'],
      });
    } finally {
      if (stdin !== 'ignore') fs.closeSync(stdin);
      if (out !== 'ignore') fs.closeSync(out);
    }
    if (child.error) return {programError: child.error.message, code: child.error.code};
    const output = capture ? new TextDecoder('utf-8', {fatal: true, ignoreBOM: true})
      .decode(fs.readFileSync(file)) : '';
    return {status: child.status ?? child.signal, output};
  } finally {
    if (temp) temp.remove();
  }
}

export function startProcess(directory, requests, ready, name, program, args, environment, paths, suffixes, wake, separate) {
  const command = prepare(directory, name, program, environment, paths, suffixes);
  if (!command.builtin) return command;
  const child = spawn(command, args, 'pipe');
  if (!child.pid) return child;
  const {stdin, stdout, stderr, pid} = child;
  let events = [], scheduled = false, disposed = false, exited = false, finished = false, stderrClosed = false;
  function notify() {
    if (scheduled || disposed) return;
    scheduled = true;
    queueMicrotask(() => {
      scheduled = false;
      if (!disposed) ready(wake);
    });
  }
  function enqueue(event, stream) {
    if (disposed || finished) return;
    events.push({event, stream});
    notify();
  }
  function closeStderr() {
    if (separate && !stderrClosed) {
      stderrClosed = true;
      enqueue({stderr: true, eof: true});
    }
  }
  function listen(stream, errorStream) {
    // Each pipe has its own incremental decoder. Hold one chunk per
    // stream until Lisp takes it, letting Node apply read backpressure.
    stream.setEncoding('utf8');
    stream.on('data', output => {
      if (errorStream && stderrClosed) return;
      if (!exited) stream.pause();
      enqueue({output, stderr: errorStream}, stream);
    });
    stream.on('error', () => stream.destroy());
    if (errorStream) stream.on('close', closeStderr);
  }
  listen(stdout, false);
  listen(stderr, separate);
  stdin.on('drain', notify).on('error', notify).on('close', notify);
  function finish() {
    if (disposed || finished) return;
    closeStderr();
    const signal = child.signalCode;
    const status = child.exitCode ?? command.builtin('node:os').constants.signals[signal];
    enqueue({status, signal});
    finished = true;
    stdout.destroy();
    stderr.destroy();
  }
  child.on('close', finish);
  child.on('exit', () => {
    if (disposed) return;
    exited = true;
    stdout.resume();
    stderr.resume();
    // A descendant can inherit the descriptors indefinitely. Drain
    // pending data through the next I/O poll, then stop at child exit.
    setImmediate(() => setImmediate(finish));
  });
  function writable() {
    return disposed || exited || !stdin.writable ? null : !stdin.writableNeedDrain;
  }
  function kill(signal = 'SIGKILL') {
    if (disposed || exited) return false;
    try {
      return globalThis.process.platform === 'win32' ? child.kill(signal) : globalThis.process.kill(-pid, signal);
    } catch {return false;}
  }
  function dispose() {
    if (disposed) return;
    kill();
    disposed = true;
    requests.delete(handle);
    events.length = 0;
    for (const stream of child.stdio) stream.destroy();
  }
  const handle = {
    pid, writable, kill, dispose,
    pending() {return events.length;},
    write(text) {return writable() === null ? null : stdin.write(text);},
    end() {
      if (writable() === null) return false;
      stdin.end();
      return true;
    },
    discardStderr() {
      if (!separate || disposed) return;
      stderrClosed = true;
      events = events.filter(({event}) => !event.stderr);
      stderr.resume();
      if (finished && !events.length) dispose();
    },
    take(allowOutput = true, allowStderr = true) {
      // Separate stderr has its own filter and EOF. A targeted wait
      // can consume either stream through termination before the other.
      for (let i = 0; i < events.length;) {
        const {event, stream} = events[i];
        const allowed = event.stderr ? allowStderr : allowOutput;
        const discard = allowed === 'discard-on-exit';
        if (!allowed || (discard && !(event.stderr ? stderrClosed : finished))) {
          ++i;
          continue;
        }
        events.splice(i, 1);
        if (finished && !events.length) dispose();
        if (stream) {
          if (!exited) stream.resume();
          if (discard) continue;
        }
        return event;
      }
      return null;
    },
  };
  requests.add(handle);
  return handle;
}
