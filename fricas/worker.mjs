import {decodeFilesystem} from './filesystem-archive.mjs';
import {createFriCAS} from './fricas.mjs';
import {compressedFile} from './app-assets.mjs';

let session;
onmessage = async ({data}) => {
  try {
    if (data.type === 'start') {
      const image = new URL('miricl.wasm.gz', import.meta.url);
      const files = compressedFile('filesystem.bin.gz').then(decodeFilesystem);
      session = await createFriCAS(image, compressedFile('fricas.wasm.gz'), files, {
        lazyFiles: true,
        progress: message => postMessage({type: 'status', message}),
        onPrompt: question => postMessage({type: 'prompt', question}),
        onOutput: output => postMessage({type: 'output', output}),
      });
      postMessage({type: 'ready', output: session.startup});
    } else if (data.type === 'evaluate') {
      postMessage({type: 'result', ...await session.evaluate(data.source, {answers: data.answers})});
    } else if (data.type === 'answer') {
      session.answer(data.text);
    }
  } catch (error) {
    postMessage({type: 'error', message: error.message, output: error.output ?? '', backtrace: error.backtrace ?? ''});
  }
};
