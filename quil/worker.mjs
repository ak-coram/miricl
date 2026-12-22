import {loadMiricl} from './miricl-loader.mjs';

try {
  postMessage({type: 'progress', message: 'Loading QVM and quilc…'});
  let execute;
  await loadMiricl(new URL('quil.wasm.gz', import.meta.url), {
    imports: {quil: {publish(callback) {execute = callback;}}}
  });
  if (typeof execute !== 'function') throw Error('The image did not initialize Quil.');
  self.onmessage = async ({data: {id, type, source, shots, target = 'linear'}}) => {
    try {
      const result = await execute(type, source, shots, target);
      if (result.error) postMessage({id, type: 'error', message: result.error});
      else postMessage({id, type: 'result', ...result});
    } catch (error) {
      postMessage({id, type: 'error', message: error.message});
    }
  };
  postMessage({type: 'ready', capabilities: ['run', 'state', 'compile']});
} catch (error) {
  postMessage({type: 'error', message: error.message});
}
