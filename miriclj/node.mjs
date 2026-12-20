// Use the packaged application for both automated tests and local Clojure input.
import fs from 'node:fs/promises';
import {createInterface} from 'node:readline/promises';
import {pathToFileURL, fileURLToPath} from 'node:url';
import path from 'node:path';
import {diagnosticUI} from '../scripts/repl-diagnostics.mjs';

export async function openNodeSession({site = new URL('../build/miriclj/site/', import.meta.url), ...options} = {}) {
  const base = site instanceof URL ? site : pathToFileURL(path.resolve(site) + path.sep);
  const {loadMiricl} = await import(new URL('miricl-loader.mjs', base));
  const vm = await loadMiricl(new URL('miriclj-image.wasm.gz', base), options);
  return {vm, evaluate: vm.evaluateClojure, get namespace() {return vm.clojureNamespace;}, close: () => vm.close()};
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  if (args[0] === '--help') {
    console.log('node miriclj/node.mjs [--native|--hir] [--trace|--trace=all] [FILE ...]');
    console.log('Use --trace for Clojure calls or --trace=all to include miricl helper frames.');
    process.exit(0);
  }
  let mode, details = false;
  while (args.length) {
    if (args[0] === '--native' || args[0] === '--hir') mode = args.shift().slice(2);
    else if (args[0] === '--trace' || args[0] === '--trace=all') details = args.shift() === '--trace' || 'all';
    else break;
  }
  const session = await openNodeSession({onOutput: text => process.stdout.write(text), onThreadError: report});
  async function submit(source, file) {
    const {value, output, quit, exitCode} = await session.evaluate(source, {file, mode});
    if (output) process.stdout.write(output);
    if (value !== undefined) console.log(value);
    if (quit) process.exitCode = exitCode;
    return quit;
  }
  function report(error) {
    if (error.output) process.stdout.write(error.output);
    console.error(error.diagnostic ? diagnosticUI.format(error.diagnostic, details, error.backtrace) : error.message);
    if (details && !error.diagnostic && error.backtrace) console.error(error.backtrace);
  }
  try {
    if (args.length) {
      for (const file of args) if (await submit(await fs.readFile(file, 'utf8'), file)) break;
    } else if (process.stdin.isTTY) {
      const input = createInterface({input: process.stdin, output: process.stdout});
      console.log('Enter Clojure forms, then a blank line to evaluate. Use (miriclj/quit), (miriclj/exit) or Ctrl+D to exit.');
      let lines = [];
      input.setPrompt(`${session.namespace}=> `); input.prompt();
      for await (const line of input) {
        if (line.trim()) lines.push(line);
        else if (lines.length) {
          try {if (await submit(lines.join('\n'), 'repl.clj')) break;}
          catch (error) {report(error);}
          lines = [];
        }
        input.setPrompt(lines.length ? '  … ' : `${session.namespace}=> `); input.prompt();
      }
    } else {
      let source = '';
      process.stdin.setEncoding('utf8');
      for await (const chunk of process.stdin) source += chunk;
      await submit(source, 'stdin.clj');
    }
  } catch (error) {
    report(error);
    process.exitCode = 1;
  } finally {session.close();}
}
