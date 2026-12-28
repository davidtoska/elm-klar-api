#!/usr/bin/env node
// Compiles all exposed modules of elm-klar-api against sibling ../elm-klar/src
// and verifies documentation comments cover every exposed value and type.
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { createRequire } from 'node:module';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const require = createRequire(import.meta.url);
const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..');
const klarSrc = path.resolve(root, '..', 'elm-klar', 'src');
if (!fs.existsSync(klarSrc)) {
  console.error(`Expected sibling elm-klar checkout at ${klarSrc}`);
  process.exit(1);
}

const elmJson = JSON.parse(fs.readFileSync(path.join(root, 'elm.json'), 'utf8'));
const exposed = elmJson['exposed-modules'];
const elmBin = require.resolve(`@elm_binaries/${process.platform}_${process.arch}/${process.platform === 'win32' ? 'elm.exe' : 'elm'}`);

const work = fs.mkdtempSync(path.join(os.tmpdir(), 'elm-klar-api-docs-'));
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
        'test-dependencies': { direct: {}, indirect: {} },
      },
      null,
      4,
    ),
  );
  const entry = path.join(work, 'All.elm');
  fs.writeFileSync(
    entry,
    `module All exposing (main)\n\n${exposed.map((m) => `import ${m}`).join('\n')}\nimport Html\n\n\nmain : Html.Html msg\nmain =\n    Html.text ""\n`,
  );
  const res = spawnSync(elmBin, ['make', entry, '--output=/dev/null'], { cwd: work, stdio: 'inherit' });
  if (res.status !== 0) process.exit(res.status ?? 1);

  // Also check every exposed module has a module doc comment and @docs covering all exposed names.
  for (const mod of exposed) {
    const file = path.join(root, 'src', ...mod.split('.')) + '.elm';
    const text = fs.readFileSync(file, 'utf8');
    const head = text.match(/^module\s+\S+\s+exposing\s*\(([\s\S]*?)\)\s*\n/m);
    if (!head) {
      console.error(`${mod}: could not parse exposing list`);
      process.exit(1);
    }
    if (!text.includes('{-|')) {
      console.error(`${mod}: missing module documentation`);
      process.exit(1);
    }
    const docsNames = new Set(
      [...text.matchAll(/^@docs\s+(.+)$/gm)].flatMap((m) => m[1].split(',').map((s) => s.trim()).filter(Boolean)),
    );
    const exposedNames = head[1]
      .split(',')
      .map((s) => s.trim().replace(/\(\.\.\)$/, ''))
      .filter(Boolean);
    const missing = exposedNames.filter((n) => !docsNames.has(n));
    if (missing.length > 0) {
      console.error(`${mod}: missing from @docs: ${missing.join(', ')}`);
      process.exit(1);
    }
  }
  console.log(`check-docs: ok (${exposed.length} module(s))`);
} finally {
  fs.rmSync(work, { recursive: true, force: true });
}
