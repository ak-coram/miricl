import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {withGitFixture} from '../../tests/git-fixture.mjs';

export async function testLauncherGit(launch) {
  await withGitFixture(async ({root, upstream, url, commit}) => {
    const source = await fs.readFile(new URL('launcher-main.clj', import.meta.url), 'utf8');
    const sha = await commit('shared namespace', {
      'lib/deps.edn': '{:paths ["source ü"]}\r\n',
      'lib/source ü/launcher/say_hello.cljc': source.replace(/\r?\n/gu, '\r\n'),
    });
    const directory = path.join(root, 'app ő');
    await fs.mkdir(directory);
    const manifest = '{:paths ["src"]\r\n :deps {example/shared {:git/url ' + JSON.stringify(url) +
      '\r\n                         :git/sha "' + sha + '" :deps/root "lib"}}}\r\n';
    const deps = path.join(directory, 'deps.edn');
    await fs.writeFile(deps, manifest);
    const mount = ['--directory', directory];
    await launch([...mount, '--prepare-deps']);
    const index = await fs.readFile(path.join(directory, 'deps/@classpath.edn'), 'utf8');
    assert.ok(index.includes(JSON.stringify(manifest)));
    assert.ok(index.includes('deps/git/' + sha + '/lib/source ü'));

    // Load only from the prepared classpath. Host and guest must agree
    // on every CRLF in the manifest, and detect a subsequent edit.
    await fs.rename(upstream, upstream + '-offline');
    const run = [...mount, '-e', "(require 'launcher.say-hello)", '-m', 'launcher.say-hello', 'from Git'];
    assert.equal((await launch(run)).trim(), '["from Git"] true');
    await fs.appendFile(deps, '; changed\r\n');
    assert.match(await launch(run, undefined, 1), /--prepare-deps/u);
  });
}
