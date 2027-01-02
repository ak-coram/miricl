// Loaded with the portable adapter. Only the Node host can start children or open sockets.
// The mount maps default-directory and redirected files. Programs and argv refer to the real host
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

function mountedPath(directory, name, fs, path) {
  if (typeof directory === 'function') return directory(name);
  const root = fs.realpathSync(directory);
  const file = fs.realpathSync(path.resolve(root, name.replace(/^\//u, '')));
  const relative = path.relative(root, file);
  if (relative === '..' || relative.startsWith('..' + path.sep) || path.isAbsolute(relative))
    throw Object.assign(Error('Path is outside the selected directory.'), {code: 'EACCES'});
  return file;
}

function prepare(directory, name, program, environment, paths, suffixes) {
  const builtin = globalThis.process?.getBuiltinModule;
  if (!builtin || directory === false) throw Error('Process execution is unavailable in this session.');
  const fs = builtin('node:fs'), path = builtin('node:path');
  let cwd;
  try {
    cwd = mountedPath(directory, name, fs, path);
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

function openRedirect(directory, name, write, fs, path) {
  let file;
  try {file = mountedPath(directory, name, fs, path);}
  catch (error) {
    if (!write || error.code !== 'ENOENT') throw error;
    // A missing target must have an existing mounted parent. Exclusive
    // creation also rejects dangling symlinks and racing replacements.
    const parent = mountedPath(directory, path.posix.dirname(name), fs, path);
    const base = path.posix.basename(name);
    if (path.basename(base) !== base) throw error;
    return fs.openSync(path.join(parent, base), 'wx');
  }
  const {O_NOFOLLOW = 0, O_RDONLY, O_WRONLY, O_TRUNC} = fs.constants;
  return fs.openSync(file, O_NOFOLLOW | (write ? O_WRONLY | O_TRUNC : O_RDONLY));
}

export function runProcess(directory, name, program, args, capture, merge, environment, paths, suffixes, input, background, files) {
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
    let child, stdin = 'ignore', out = 'ignore', err = 'ignore';
    try {
      if (files) {
        let filename, operation;
        function open(target, action, write) {
          filename = path.posix.resolve('/', name, target);
          operation = action;
          // resolve drops a trailing slash. Never truncate a regular file
          // when the supplied path requires a directory.
          if (target.endsWith('/')) throw Error('Expected a file name.');
          return openRedirect(directory, filename, write, fs, path);
        }
        try {
          if (files[0] !== null) stdin = open(files[0], 'Opening process input file', false);
          if (files[1] !== null) out = open(files[1], 'Opening process output file', true);
          if (files[2] !== null) err = open(files[2], 'Cannot redirect stderr', true);
        } catch (error) {
          return {fileError: error.message, filename, operation, code: error.code};
        }
      }
      if (input) {
        const source = path.join(temp.path, 'input');
        fs.writeFileSync(source, input, {flag: 'wx', mode: 0o600});
        stdin = fs.openSync(source, 'r');
      }
      if (background) {
        // Destination 0 has no process object or callbacks. The child
        // owns its copy of the input fd and may outlive this session.
        child = spawn(command, args, [stdin, 'ignore', err]);
        if (!child.pid) return child;
        child.unref();
        return {status: null, output: ''};
      }
      if (capture) out = fs.openSync(file, 'wx', 0o600);
      child = builtin('node:child_process').spawnSync(executable, args, {
        cwd, env, shell: false, stdio: [stdin, out, merge ? out : err],
      });
    } finally {
      if (stdin !== 'ignore') fs.closeSync(stdin);
      if (out !== 'ignore') fs.closeSync(out);
      if (err !== 'ignore') fs.closeSync(err);
    }
    if (child.error) return {programError: child.error.message, code: child.error.code};
    const output = capture ? fs.readFileSync(file, 'latin1') : '';
    return {status: child.status ?? child.signal, output};
  } finally {
    if (temp) temp.remove();
  }
}

function notifier(requests, handle, ready, wake) {
  let scheduled = false;
  return () => {
    if (scheduled || !requests.has(handle)) return;
    scheduled = true;
    queueMicrotask(() => {
      scheduled = false;
      if (requests.has(handle)) ready(wake);
    });
  };
}

export function startProcess(directory, requests, ready, name, program, args, environment, paths, suffixes, wake, separate) {
  const command = prepare(directory, name, program, environment, paths, suffixes);
  if (!command.builtin) return command;
  function launch(reader, writer) {
    const child = spawn(command, args, writer ? ['pipe', writer, writer] : 'pipe');
    return child.pid ? watchChild(command, child, requests, ready, wake, separate, reader) : child;
  }
  if (separate || globalThis.process.platform === 'win32') return launch();

  // Node's 'pipe' entries create independent descriptors. For mixed
  // output, give spawn one writable socket twice so writes stay ordered
  // without passing the command, arguments or environment through a shell.
  const {builtin, fs, path} = command;
  const net = builtin('node:net'), {once} = builtin('node:events');
  let reader, writer;
  const request = {
    pending() {return 0;},
    async connect() {
      requests.add(request);
      const server = net.createServer();
      let temp, input, output;
      try {
        temp = fs.mkdtempDisposableSync(path.join(builtin('node:os').tmpdir(), 'miriel-'));
        const file = path.join(temp.path, 'out');
        server.listen({path: file, exclusive: true});
        await once(server, 'listening');
        if (!requests.has(request) || !fs.lstatSync(file).isSocket()) return;
        output = net.createConnection(file);
        await Promise.all([once(server, 'connection').then(([socket]) => {input = socket;}),
          once(output, 'connect')]);
        // Closing the VM or unwinding a wait can discard this request
        // before the sockets connect. Never hand off a cancelled pair.
        if (requests.has(request)) {
          reader = input;
          writer = output;
          input = output = undefined;
        }
      } catch (error) {
        // A sandbox or an unsuitable temporary directory can prevent
        // local IPC. Keep the two-pipe fallback used by sync callbacks.
        if (!['EPERM', 'EACCES', 'ERR_ACCESS_DENIED', 'ENOENT', 'ENOTDIR', 'EROFS', 'EAFNOSUPPORT',
              'ENOTSUP', 'ENAMETOOLONG', 'EINVAL'].includes(error.code)) throw error;
      } finally {
        input?.destroy();
        output?.destroy();
        server.close();
        temp?.remove();
      }
    },
    launch() {
      const result = launch(reader, writer);
      if (result.pid) reader = undefined; // The child handle owns it now.
      return result;
    },
    dispose() {
      requests.delete(request);
      reader?.destroy();
      writer?.destroy();
    },
  };
  return request;
}

function watchChild(command, child, requests, ready, wake, separate, merged) {
  const {stdin, stderr, pid} = child;
  const stdout = merged ?? child.stdout;
  let events = [], disposed = false, exit = false, finished = false, stderrClosed = false;
  function enqueue(event, stream) {
    if (disposed || finished) return;
    // Collect consecutive writes until Lisp reads them or the stream
    // reaches its normal buffer size. Keep one pending batch per stream
    // and never move a write across output from another descriptor.
    const last = events.at(-1);
    if (!exit && stream && last?.stream === stream) {
      last.event.output += event.output;
    } else {
      if (!exit) last?.stream?.pause();
      events.push({event, stream});
      notify();
    }
    if (!exit && stream && events.at(-1).event.output.length >= stream.readableHighWaterMark)
      stream.pause();
  }
  function closeStderr() {
    if (separate && !stderrClosed) {
      stderrClosed = true;
      enqueue({stderr: true, output: '', fromError: true});
      enqueue({stderr: true, eof: true});
    }
  }
  function listen(stream, errorStream) {
    // Keep octets intact until Lisp selects a decoder at the wait point.
    // Latin1 carries one byte per JS character through the string bridge.
    stream.on('data', output => {
      if (errorStream && stderrClosed) return;
      enqueue({output: output.toString('latin1'), stderr: errorStream, fromError: stream === stderr}, stream);
    });
    stream.on('error', () => stream.destroy());
    if (errorStream) stream.on('close', closeStderr);
  }
  function finish() {
    if (disposed || finished) return;
    closeStderr();
    // Empty chunks flush incomplete characters before the sentinel.
    enqueue({output: ''});
    if (!separate && stderr) enqueue({output: '', fromError: true});
    enqueue(exit);
    finished = true;
    stdout.destroy();
    stderr?.destroy();
  }
  // ChildProcess doesn't track inherited descriptors. Its close event
  // can precede the last read on the shared socket.
  if (!merged) child.on('close', finish);
  child.on('exit', (code, signal) => {
    if (disposed) return;
    // Status queries can observe death before a wait drains the streams
    // and delivers this same result to the sentinel.
    exit = {status: code ?? command.builtin('node:os').constants.signals[signal], signal};
    stdout.resume();
    stderr?.resume();
    // A descendant can inherit the descriptors indefinitely. Drain
    // pending data through the next I/O poll, then stop at child exit.
    setImmediate(() => setImmediate(finish));
  });
  function writable() {
    return disposed || exit || !stdin.writable ? null : !stdin.writableNeedDrain;
  }
  function kill(signal = 'SIGKILL') {
    if (disposed) return false;
    // Lisp can still have output and the exit notification to read.
    // Don't signal a reaped PID, but keep rejecting unknown signal names.
    if (exit) {
      if (typeof signal === 'string' && !Object.hasOwn(command.builtin('node:os').constants.signals, signal))
        return false;
      return null;
    }
    try {
      return globalThis.process.platform === 'win32' ? child.kill(signal) : globalThis.process.kill(-pid, signal);
    } catch (error) {return error.code === 'ESRCH' ? null : false;}
  }
  function dispose() {
    if (disposed) return;
    kill();
    disposed = true;
    requests.delete(handle);
    events.length = 0;
    stdin.destroy();
    stdout.destroy();
    stderr?.destroy();
  }
  const handle = {
    pid, writable, kill, dispose,
    get exit() {return exit;},
    pending() {return events.length;},
    write(bytes) {return writable() === null ? null : stdin.write(bytes, 'latin1');},
    end() {
      // The child's input can close before Lisp consumes its queued
      // output and exit. EOF is idempotent until the handle is gone.
      if (disposed) return false;
      if (writable() !== null) stdin.end();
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
        if (stream && !exit) stream.resume();
        if (discard && event.output !== undefined) continue;
        return event;
      }
      return null;
    },
  };
  requests.add(handle);
  const notify = notifier(requests, handle, ready, wake);
  listen(stdout, false);
  if (stderr) listen(stderr, separate);
  stdin.on('drain', notify).on('error', notify).on('close', notify);
  return handle;
}

// Keep sockets in the same VM-owned set as children. A listener owns its
// pending accepts until Lisp takes them. Accepted streams then outlive it.
export function startNetwork(directory, requests, ready, host, port, family, server, backlog, wake) {
  const builtin = globalThis.process?.getBuiltinModule;
  if (!builtin || directory === false) throw Error('Network processes are unavailable in this session.');
  const net = builtin('node:net');
  const ip = net.isIP(host);
  if (ip && family && family !== ip) throw Error('Address does not match the requested family.');

  function endpoint(stream, listening) {
    const events = [];
    let pendingAccepts = 0;
    function enqueue(event) {
      if (!requests.has(handle)) return;
      events.push(event);
      notify();
    }
    function writable() {
      return listening || !stream.writable ? null : !stream.writableNeedDrain;
    }
    // Keep input in Node's bounded read buffer until Lisp polls. A single
    // read can cover several writes that arrived during the last filter.
    function buffered() {
      return !listening && stream.readableLength && requests.has(handle);
    }
    const handle = {
      pending() {return events.length + (buffered() ? 1 : 0);},
      take(read) {
        const event = events[0];
        // Opening precedes input, and input precedes EOF or an error.
        if (!event?.open && buffered()) {
          if (!read) return null;
          // Node 26 reads one chunk per call. Drain what's ready without
          // asking the stream to grow its high water mark.
          let output = '', chunk;
          while ((chunk = stream.read()) !== null) output += chunk.toString('latin1');
          return {output};
        }
        if (!event || (!read && (event.client || event.output !== undefined))) return null;
        events.shift();
        if (event.client) {
          --pendingAccepts;
          event.client.resume();
        }
        return event;
      },
      dispose() {
        if (!requests.delete(handle)) return;
        for (const event of events) event.client?.dispose();
        events.length = 0;
        if (listening) stream.close();
        else stream.destroy();
      },
      resume() {
        stream.on('readable', () => {
          if (stream.readableLength) notify();
          else stream.read(0); // EOF without data.
        });
      },
      writable,
      write(bytes) {return writable() === null ? null : stream.write(bytes, 'latin1');},
      end() {
        if (writable() === null) return false;
        stream.end();
        return true;
      },
    };
    requests.add(handle);
    const notify = notifier(requests, handle, ready, wake);
    function failure(error) {
      enqueue({status: Math.abs(error.errno || 1), error: error.message});
    }
    function contact(socket) {
      return {local: socket.localAddress, localPort: socket.localPort,
        remote: socket.remoteAddress, remotePort: socket.remotePort};
    }
    if (listening) {
      stream.on('error', failure);
      stream.on('listening', () => {
        if (!requests.has(handle)) return stream.close();
        const {address, port} = stream.address();
        enqueue({open: true, local: address, localPort: port});
      });
      stream.on('connection', socket => {
        // Node accepts in the event loop, even when Lisp has stopped the
        // listener. Hold at most the requested backlog of paused sockets.
        if (!requests.has(handle) || pendingAccepts >= backlog) return socket.destroy();
        ++pendingAccepts;
        enqueue({client: endpoint(socket, false), ...contact(socket)});
      });
    } else {
      let error, finished = false;
      stream.on('connect', () => {
        enqueue({open: true, ...contact(stream)});
        handle.resume();
      });
      stream.on('drain', notify);
      stream.on('error', cause => {error = cause;});
      function finish() {
        if (finished) return;
        finished = true;
        if (!error || stream.bytesRead) enqueue({output: ''});
        if (error) failure(error);
        else enqueue({status: 0});
      }
      stream.on('end', finish).on('close', finish);
    }
    return handle;
  }

  // A filter must be able to reply to bytes received just before EOF.
  // Lisp closes the socket after dispatching the queued input and EOF.
  const stream = server ? net.createServer({pauseOnConnect: true, allowHalfOpen: true})
    : new net.Socket({allowHalfOpen: true});
  const handle = endpoint(stream, server);
  try {
    if (!server) stream.connect({host, port, family});
    else if (ip) stream.listen({host, port, backlog});
    else {
      // Server.listen does not take a family option.
      builtin('node:dns').lookup(host, {family}, (error, address) => {
        if (!requests.has(handle)) return;
        if (error) stream.emit('error', error);
        else stream.listen({host: address, port, backlog});
      });
    }
    return handle;
  } catch (error) {
    handle.dispose();
    throw error;
  }
}
