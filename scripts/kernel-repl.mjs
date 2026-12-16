// Persistent host/guest REPLs with file queues, so tools need no interactive
// stdin writes. Each request is ordinary Lisp source; sessions keep definitions.
import fs from 'node:fs/promises';
import {createWriteStream} from 'node:fs';
import path from 'node:path';
import {spawn} from 'node:child_process';
import {setTimeout as delay} from 'node:timers/promises';
import {Miricl} from './miricl.mjs';
import {HostFilesystem} from './host-filesystem.mjs';

const [action, name, ...args] = process.argv.slice(2);
if (!/^[a-z0-9-]+$/.test(name ?? '')) throw Error('Supply a session name: lowercase letters, digits, hyphens');
// Workspace files are shared by sandboxed clients and the approved host
// process; their private /tmp mounts need not refer to the same directory.
const directory = path.resolve('build', 'kernel-repl', name);
await fs.mkdir(directory, {recursive: true});
const quoteLisp = value => '"' + value.replaceAll('\\', '\\\\').replaceAll('"', '\\"') + '"';

if (action === 'submit') {
  const id = `${Date.now()}-${process.pid}`;
  const source = await fs.readFile(args[0], 'utf8');
  const temporary = path.join(directory, `${id}.tmp`);
  await fs.writeFile(temporary, source);
  await fs.rename(temporary, path.join(directory, `${id}.lisp`));
  console.log(id);
} else if (action === 'result') {
  const id = args[0];
  if (!/^\d+-\d+$/.test(id ?? '')) throw Error('Invalid request id');
  try {
    console.log(await fs.readFile(path.join(directory, `${id}.result`), 'utf8'));
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
    console.log('Request is pending.');
  }
} else if (action === 'start') {
  const [kind, imagePath] = args;
  let host, vm, filesystem;
  const serverLock = await fs.open(path.join(directory, 'server.lock'), 'wx');
  await serverLock.writeFile(String(process.pid));
  const log = createWriteStream(path.join(directory, 'server.log'), {flags: 'a'});
  const report = data => { process.stdout.write(data); log.write(data); };
  const project = path.resolve(process.env.MIRICL_PROJECT_DIRECTORY ?? '.');
  try {
    if (kind === 'host') {
      const heap = process.env.MIRICL_SBCL_DYNAMIC_SPACE_SIZE ?? '8192';
      if (!/^[1-9][0-9]*$/.test(heap)) throw Error('MIRICL_SBCL_DYNAMIC_SPACE_SIZE must be a positive number of MiB.');
      host = spawn(process.env.SBCL ?? 'sbcl', ['--dynamic-space-size', heap, '--noinform', '--disable-debugger',
        '--load', process.env.QUICKLISP_SETUP ?? '/home/ak/quicklisp/setup.lisp',
        '--eval', '(require :asdf)',
        ...(process.env.MIRICL_PROJECT_DIRECTORY ? ['--eval',
          `(asdf:initialize-source-registry '(:source-registry (:directory ${quoteLisp(project + path.sep)}) :inherit-configuration))`] : []),
        '--eval', `(asdf:load-asd (truename ${quoteLisp(path.join(project, 'miricl.asd'))}))`,
        '--eval', '(ql:quickload :miricl)'], {stdio: ['pipe', 'pipe', 'pipe']});
      host.stdout.on('data', report);
      host.stderr.on('data', report);
      host.on('exit', code => { console.error(`SBCL exited: ${code}`); process.exitCode = code ?? 1; });
    } else if (kind === 'native') {
      if (!imagePath) throw Error('Supply an existing native compiler image path');
      const {loadMiricl} = await import('./miricl-loader.mjs');
      vm = await loadMiricl(await fs.readFile(imagePath));
      filesystem = new HostFilesystem(vm, project);
      vm.evaluate('(unless (eq miricl-compiler::*compiler-state* :ready) (error "Native queue requires a precompiled compiler image.")) (values)');
    } else if (kind === 'wasm') {
      if (!imagePath) throw Error('Supply the interpreter or cold image path');
      vm = await Miricl.instantiate(await fs.readFile(imagePath));
      filesystem = new HostFilesystem(vm, project);
      vm.evaluate('(setq miricl-compiler:*compile-evaluations* nil miricl-compiler::*compiler-state* :interpreted)');
      const backendPresent = vm.evaluate("(if (fboundp 'miricl-compiler:emit-native-module) t nil)").output === 'T\n';
      const sources = backendPresent ? ['wasm-compiler'] : [
        'whole-program', 'hir-reconstruction', 'compiler-statistics', 'standard-contracts', 'hir-types',
        'hir-optimize', 'wasm-compiler', 'wasm-optimizer', 'wasm-disassembly',
      ];
      for (const source of sources)
        await vm.evaluateAsync(await fs.readFile(path.join(project, source + '.lisp'), 'utf8'), {eof: true});
      vm.evaluate('(in-package :cl-user)');
    } else throw Error('Session kind must be host, wasm, or native');
    console.log(`Queue REPL ready: ${name} (${kind})`);
    while (!host || host.exitCode === null) {
      const requests = (await fs.readdir(directory)).filter(file => file.endsWith('.lisp')).sort();
      for (const request of requests) {
        const input = path.join(directory, request);
        const output = input.replace(/\.lisp$/, '.result');
        try { await fs.access(output); continue; } catch (error) { if (error.code !== 'ENOENT') throw error; }
        if (host) {
          // WITH-OPEN-FILE closes/flushes the answer before the server advances.
          // A condition aborts only this request, keeping the REPL available.
          host.stdin.write(`(with-open-file (out ${quoteLisp(output + '.tmp')} :direction :output :if-exists :supersede) (let ((*standard-output* out) (*error-output* out) (*trace-output* out) (*package* (find-package :cl-user))) (handler-case (load ${quoteLisp(input)} :print t) (error (e) (format out "~%REQUEST ERROR: ~A~%" e))))) (rename-file ${quoteLisp(output + '.tmp')} ${quoteLisp(output)})\n`);
          while (host.exitCode === null) {
            try { await fs.access(output); break; } catch (error) { if (error.code !== 'ENOENT') throw error; }
            await delay(50);
          }
        } else {
          let answer;
          try {
            const result = await vm.evaluateAsync(await fs.readFile(input, 'utf8'));
            answer = result.output;
          } catch (error) { answer = `REQUEST ERROR: ${error.stack}\n`; }
          // Host callbacks cannot reenter an active evaluator. Publish only
          // after it settles, before declaring this request complete.
          try { await filesystem.publish(); }
          catch (error) { answer += `REQUEST ERROR publishing output: ${error.stack}\n`; }
          await fs.writeFile(output, answer);
        }
        console.log(`Finished ${request}`);
      }
      await delay(100);
    }
  } finally {
    filesystem?.close();
    vm?.close();
    log.end();
    await serverLock.close();
    await fs.unlink(path.join(directory, 'server.lock'));
  }
} else throw Error('Usage: kernel-repl.mjs start NAME host|wasm|native [IMAGE], submit NAME FILE, result NAME REQUEST');
