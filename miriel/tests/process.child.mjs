// Installed only under work/ in the temporary mount. Alternate writes so
// concatenating two separate streams cannot pass the merged-output checks.
import {readFileSync, writeSync} from 'node:fs';

const [status, ...args] = process.argv.slice(2);
// A handshake over stdin forces the decoder to see a split code point.
const split = status === 'stream' && Buffer.from('out\n😀');
writeSync(1, split ? split.subarray(0, -2) : 'out\n');
writeSync(2, 'err\n');
if (status === 'send') {
  const {createConnection} = await import('node:net');
  const socket = createConnection({host: '127.0.0.1', port: Number(args[0])});
  socket.end(args[1], () => socket.destroy());
} else if (status === 'stdin' || split) {
  const input = readFileSync(0);
  if (args.length && input.toString() !== args[0]) process.exitCode = 1;
  if (split) writeSync(1, split.subarray(-2));
  writeSync(1, input);
} else {
  writeSync(1, status === 'invalid' ? Buffer.of(0xff) : args.join('\n'));
  if (status !== 'invalid') process.exitCode = Number(status);
}
