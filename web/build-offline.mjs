import { createHash } from 'node:crypto';
import { readFile, readdir, writeFile } from 'node:fs/promises';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';

const dist = new URL('./dist/', import.meta.url);
const files = (await readdir(dist, { recursive: true, withFileTypes: true }))
  .filter((entry) => entry.isFile())
  .map((entry) => pathToFileURL(join(entry.parentPath, entry.name)).href.slice(dist.href.length))
  .filter((path) => path !== 'sw.js')
  .sort();
const hash = createHash('sha256');
for (const path of files) {
  hash.update(path).update('\0').update(await readFile(new URL(path, dist)));
}
const worker = await readFile(new URL('./service-worker.js', import.meta.url), 'utf8');
const version = hash.update(worker).digest('hex').slice(0, 16);
await writeFile(new URL('sw.js', dist),
  `const release = ${JSON.stringify(version)};\nconst files = ${JSON.stringify(files)};\n${worker}`);
