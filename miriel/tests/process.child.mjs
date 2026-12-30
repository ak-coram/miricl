// Installed only under work/ in the temporary mount. Alternate writes so
// concatenating two separate streams cannot pass the merged-output checks.
import {readFileSync, writeSync} from 'node:fs';

const [status, ...args] = process.argv.slice(2);
writeSync(1, 'out\n');
writeSync(2, 'err\n');
if (status === 'stdin') {
  const input = readFileSync(0);
  if (args.length && input.toString() !== args[0]) process.exitCode = 1;
  writeSync(1, input);
} else {
  writeSync(1, status === 'invalid' ? Buffer.of(0xff) : args.join('\n'));
  if (status !== 'invalid') process.exitCode = Number(status);
}
