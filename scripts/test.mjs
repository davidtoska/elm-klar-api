#!/usr/bin/env node
// Runs elm-test in a temporary application workspace pointing at ../elm-klar/src,
// so tests run without publishing davidtoska/elm-klar first.
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const klarSrc = path.resolve(root, '..', 'elm-klar', 'src');
if (!fs.existsSync(klarSrc)) {
  console.error(`Expected sibling elm-klar checkout at ${klarSrc}`);
  process.exit(1);
}

const work = fs.mkdtempSync(path.join(os.tmpdir(), 'elm-klar-api-test-'));
try {
  fs.writeFileSync(
    path.join(work, 'elm.json'),
    JSON.stringify(
      {
        type: 'application',
        'source-directories': [path.join(root, 'src'), klarSrc],
        'elm-version': '0.19.3',
        dependencies: {
          direct: {
            'elm/browser': '1.0.2',
            'elm/core': '1.0.5',
            'elm/file': '1.0.5',
            'elm/html': '1.0.0',
            'elm/http': '2.0.0',
            'elm/json': '1.1.3',
            'elm/time': '1.0.0',
            'elm/url': '1.0.0',
          },
          indirect: {
            'elm/bytes': '1.0.8',
            'elm/virtual-dom': '1.0.3',
          },
        },
        'test-dependencies': {
          direct: {
            'elm-explorations/test': '2.2.1',
          },
          indirect: {
            'elm/random': '1.0.0',
          },
        },
      },
      null,
      4,
    ),
  );
  fs.symlinkSync(path.join(root, 'tests'), path.join(work, 'tests'), 'dir');
  const elmTest = path.join(root, 'node_modules', '.bin', process.platform === 'win32' ? 'elm-test.cmd' : 'elm-test');
  const res = spawnSync(elmTest, ['--workers', '2', ...process.argv.slice(2)], { cwd: work, stdio: 'inherit' });
  process.exitCode = res.status ?? 1;
} finally {
  fs.rmSync(work, { recursive: true, force: true });
}
