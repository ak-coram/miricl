// Use the packaged application for both automated tests and local Clojure input.
import fs from 'node:fs/promises';
import {createInterface} from 'node:readline/promises';
import {pathToFileURL, fileURLToPath} from 'node:url';
import path from 'node:path';

export async function openNodeSession({site = new URL('../build/miriclj/site/', import.meta.url), ...options} = {}) {
  const base = site instanceof URL ? site : pathToFileURL(path.resolve(site) + path.sep);
  const {loadMiricl} = await import(new URL('miricl-loader.mjs', base));
  const vm = await loadMiricl(new URL('miriclj-image.wasm.gz', base), options);
  return {vm, evaluate: vm.evaluateClojure, get namespace() {return vm.clojureNamespace;}, close: () => vm.close()};
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const args = process.argv.slice(2);
  if (args[0] === '--native') args.shift();
  const session = await openNodeSession({onOutput: text => process.stdout.write(text)});
  async function submit(source, file) {
    const {value, output} = await session.evaluate(source, {file});
    if (output) process.stdout.write(output);
    if (value !== undefined) console.log(value);
  }
  try {
    if (args.length) {
      for (const file of args) await submit(await fs.readFile(file, 'utf8'), file);
    } else if (process.stdin.isTTY) {
      const input = createInterface({input: process.stdin, output: process.stdout});
      console.log('Enter Clojure forms, then a blank line to evaluate. Use Ctrl+D to exit.');
      let lines = [];
      input.setPrompt(`${session.namespace}=> `); input.prompt();
      for await (const line of input) {
        if (line.trim()) lines.push(line);
        else if (lines.length) {
          try {await submit(lines.join('\n'), 'repl.clj');}
          catch (error) {console.error(error.message);}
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
  } finally {session.close();}
}
