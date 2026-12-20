import {decodeFilesystem} from './filesystem-archive.mjs';
import {createAcl2} from './acl2.mjs';
import {compressedFile} from './app-assets.mjs';

let session, starting = false;
onmessage = async ({data}) => {
  try {
    if (data.type === 'start') {
      if (session || starting) throw new Error('ACL2 has already been started.');
      starting = true;
      postMessage({type: 'status', message: 'Loading ACL2 assets'});
      const manifest = await fetch(new URL('build.json', import.meta.url), {cache: 'no-store'});
      if (!manifest.ok) throw new Error('The ACL2 build manifest is unavailable.');
      const build = await manifest.json();
      if (!build.coreAvailable)
        throw new Error('The ACL2 core is not included in this frontend preview.');
      const image = build.initializedWorld ? `acl2-image.wasm.gz?v=${build.imageSha256}` : 'miricl.wasm.gz';
      const core = build.initializedWorld ? null : compressedFile('acl2.wasm.gz');
      const files = build.initializedWorld ? [] : compressedFile('filesystem.bin.gz').then(decodeFilesystem);
      session = await createAcl2(new URL(image, import.meta.url), core, files, {
        booksURL: new URL(`books/filesystem.bin.gz?v=${build.books.sha256}`, import.meta.url),
        progress: message => postMessage({type: 'status', message}),
        onOutput: output => postMessage({type: 'output', output}),
      });
      postMessage({type: 'ready', output: session.startup});
    } else if (data.type === 'evaluate') {
      if (!session) throw new Error('ACL2 is not ready.');
      postMessage({type: 'result', ...await session.evaluate(data.source)});
    }
  } catch (error) {
    postMessage({type: 'error', message: error.message, output: error.output ?? '',
      backtrace: error.backtrace ?? '', fatal: !session || Boolean(error.fatal)});
  } finally {if (data.type === 'start') starting = false;}
};
