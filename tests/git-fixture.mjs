import {execFileSync} from 'node:child_process';
import fs from 'node:fs/promises';
import path from 'node:path';
import {pathToFileURL} from 'node:url';

// Each run owns a disposable upstream. Use a file URL so even paths with
// spaces, non-ASCII characters and a literal # exercise Git's transport.
export async function withGitFixture(run) {
  await fs.mkdir('build', {recursive: true});
  const root = await fs.mkdtemp(path.resolve('build', 'Git dependencies ü-'));
  const upstream = path.join(root, 'library #1');
  const git = (...args) => execFileSync(process.platform === 'win32' ? 'git.exe' : 'git',
    ['-c', 'user.name=Test', '-c', 'user.email=test@example.invalid', '-c', 'core.autocrlf=false', ...args],
    {cwd: upstream, encoding: 'utf8', windowsHide: true,
      env: {GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null', PATH: process.env.PATH,
            SystemRoot: process.env.SystemRoot, TEMP: process.env.TEMP, TMP: process.env.TMP}}).trim();
  async function commit(name, files) {
    for (const [file, text] of Object.entries(files)) {
      const target = path.join(upstream, file);
      await fs.mkdir(path.dirname(target), {recursive: true});
      await fs.writeFile(target, text);
    }
    git('add', '--', '.');
    git('commit', '--quiet', '-m', name);
    return git('rev-parse', 'HEAD');
  }
  try {
    await fs.mkdir(upstream);
    git('init', '--quiet', '--template=', '.');
    return await run({root, upstream, url: pathToFileURL(upstream).href, commit});
  } finally {
    await fs.rm(root, {recursive: true, force: true});
  }
}
