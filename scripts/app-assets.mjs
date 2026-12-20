import {loadMiricl, readMiriclFile} from './miricl-loader.mjs';

// Pass images straight to loadMiricl. Only files mounted in the guest
// need their entire contents before startup.
export const compressedFile = name => readMiriclFile(new URL(name, import.meta.url));

// Browser workers start the file downloads alongside image compilation.
// Node callers can supply the files directly.
export async function loadApplication(image, options, ...files) {
  const opening = loadMiricl(image, options);
  try {
    return await Promise.all([opening, ...files]);
  } catch (error) {
    // A file download may fail before the interpreter finishes starting.
    opening.then(vm => vm.close(), () => {});
    throw error;
  }
}
