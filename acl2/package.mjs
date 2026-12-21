import fs from 'node:fs/promises';
import path from 'node:path';

export async function prepare(output, build) {
  const books = JSON.parse(await fs.readFile(path.join(output, 'books/manifest.json'), 'utf8'));
  if (books.revision !== build.revision || books.archive.sha256 !== build.runtime['books/filesystem.bin.gz'])
    throw Error('Expected the matching ACL2 math books.');
  const escape = text => String(text).replace(/[&<>"']/gu, char =>
    ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;'}[char]));
  const groups = books.selection.mathDirectories.map(prefix => {
    const entries = books.books.filter(book => book.path.startsWith(prefix + '/'));
    if (!entries.length) return '';
    return `<details><summary>${escape(prefix)} (${entries.length})</summary><ul class="book-list">${entries.map(book =>
      `<li><code>${escape(book.path)}</code> <small>${book.bytes.toLocaleString('en-US')} bytes</small></li>`).join('')}</ul></details>`;
  }).join('\n');
  const catalog = `<p>${books.books.length} selected math books · ${(books.archive.bytes / 1048576).toFixed(2)} MiB source download. <a href="books/manifest.json">Full file manifest</a> · <a href="books/filesystem.bin.gz" download>Download source artifact</a></p>${groups}`;
  const page = path.join(output, 'index.html');
  const startupNote = build.initializedWorld ? '' : `<p class="preview-note">${!build.coreAvailable
    ? 'Frontend preview. This build does not include the ACL2 prover.'
    : 'Development preview. The native prover initializes its logical world in the browser, which can take several minutes.'}</p>`;
  await fs.writeFile(page, (await fs.readFile(page, 'utf8')).replace('<!-- BOOK-CATALOG -->', catalog)
    .replace('<!-- STARTUP-NOTE -->', startupNote));
}
