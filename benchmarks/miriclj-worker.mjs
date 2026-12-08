// Fresh process used by run-miriclj.mjs, serving batches on stdin.
import {readFileSync} from 'node:fs';
import {createInterface} from 'node:readline';
import {openNodeSession} from '../miriclj/node.mjs';

const [site, fixture, inspections] = process.argv.slice(2);
const session = await openNodeSession({site, onOutput: text => process.stderr.write(text)});
async function evaluate(source, file) {
  const {value, output, aborted} = await session.evaluate(source, {mode: 'native', file});
  if (aborted) throw Error(output || 'Evaluation aborted');
  return {value, output};
}
try {
  await evaluate(readFileSync(fixture, 'utf8'), fixture);
  if (inspections) {
    for (const name of inspections.split(',')) {
      console.log('\n---- ' + name + ' ----');
      if (name.startsWith('cl:')) {
        const {output} = await session.vm.evaluateAsync(`(disassemble #'${name.slice(3)})`, {eof: true});
        console.log(output);
      } else {
        const {output} = await evaluate(`(disassemble #'${name})`, 'inspection.clj');
        console.log(output);
      }
    }
  } else {
    const {value} = await evaluate('(bench-check (bench-run))', 'cold.clj');
    console.log('COLD', value);
    for (const name of ['miriclj-clock.clj', 'miriclj-batch.clj']) {
      await evaluate(readFileSync(new URL(name, import.meta.url), 'utf8'), name);
    }
    const resolution = await evaluate('(bench-resolution)', 'clock-resolution.clj');
    console.log('READY', resolution.value, process.version, process.versions.v8);
    for await (const line of createInterface({input: process.stdin})) {
      if (!/^[1-9][0-9]*$/u.test(line)) throw Error('Expected positive batch size');
      const sample = await evaluate(`(bench-sample ${line})`, 'sample.clj');
      console.log('BATCH', sample.value);
    }
  }
} finally {
  session.close();
}
