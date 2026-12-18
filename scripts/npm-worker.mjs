import {parentPort, workerData} from 'node:worker_threads';
import {prepareJs} from './prepare-js.mjs';

const {directory, declarations, definition, update, key, system} = workerData;
prepareJs(directory, declarations, update, key, system, definition).then(
  result => parentPort.postMessage({result}),
  error => parentPort.postMessage({error: String(error.message || error)}));
