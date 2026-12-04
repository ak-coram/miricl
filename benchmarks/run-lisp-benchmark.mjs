import {readFileSync} from 'node:fs';
import {createHash} from 'node:crypto';
import {spawnSync} from 'node:child_process';
import {basename} from 'node:path';
import {fileURLToPath} from 'node:url';
import {loadMiricl} from '../scripts/miricl-loader.mjs';

export async function runLispBenchmark(runtime, sourceURL, expression, outputMarker, prerequisites = []) {
  const fixture = fileURLToPath(sourceURL);
  const bytes = readFileSync(fixture);
  const sha256 = value => createHash('sha256').update(value).digest('hex');
  const files = prerequisites.map(url => {
    const file = fileURLToPath(url);
    return {file, bytes: readFileSync(file)};
  });
  const sources = files.map(({file, bytes}) => ({file: basename(file), sha256: sha256(bytes)}));
  files.push({file: fixture, bytes});
  if (runtime === 'sbcl') {
    const cmd = process.env.SBCL || 'sbcl';
    const version = spawnSync(cmd, ['--version'], {encoding: 'utf8'});
    if (version.status !== 0) throw version.error || Error('Cannot identify SBCL');
    console.log(JSON.stringify({runtime, version: version.stdout.trim(), source: sha256(bytes), prerequisites: sources, expression}));
    const result = spawnSync(cmd, ['--noinform', '--disable-debugger', '--no-userinit', '--no-sysinit',
      ...files.flatMap(({file}) => ['--load', file]), '--eval', expression, '--quit'], {stdio: 'inherit'});
    if (result.status !== 0) throw result.error || Error('SBCL benchmark failed');
    return;
  }
  const image = readFileSync(runtime);
  console.log(JSON.stringify({runtime, imageFileSha256: sha256(image), source: sha256(bytes),
    prerequisites: sources, node: process.version, flags: process.execArgv, expression}));
  const vm = await loadMiricl(image);
  try {
    const evaluate = async code => {
      const result = await vm.evaluateAsync(code, {eof: true});
      if (result.error || result.incomplete) throw Error(result.output);
      return result.output.trim();
    };
    const policy = await evaluate('(list miricl-compiler::*compiler-state* miricl-compiler:*compile-evaluations*)');
    if (policy !== '(:READY T)') throw Error('Expected native compiler with compilation enabled, found ' + policy);
    for (const {file, bytes: contents} of files) {
      const path = '/' + basename(file);
      vm.mountFile(path, contents);
      await evaluate(`(load "${path}")`);
    }
    const output = await evaluate(expression);
    if (!output.endsWith('T') || !output.includes(outputMarker)) throw Error('Incomplete output: '+output);
    console.log(output);
  } finally {
    vm.close();
  }
}
