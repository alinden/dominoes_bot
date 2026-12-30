import { readFile } from 'node:fs/promises';
import { transaction } from './lib/database.mjs';

const read = async (name) => JSON.parse(await readFile(new URL(`../web/src/${name}`, import.meta.url)));
const replays = await read('tactics-replays.json');
const catalog = [
  { id: '47e7df9', firstTurn: 11, spinner: 9, position: await read('tactics-draw-position.json') },
  { id: '3101527', firstTurn: 7, spinner: 20, position: await read('tactics-position.json') },
  ...await read('tactics-puzzle-pack.json'),
];
let added = 0;
await transaction(async (db) => {
  for (const puzzle of catalog) {
    const replay = replays[puzzle.id];
    if (!replay) throw new Error(`Missing replay for ${puzzle.id}`);
    const result = await db.query(
      'INSERT INTO rated_puzzles (id, version, payload) VALUES ($1, 1, $2) ON CONFLICT DO NOTHING',
      [puzzle.id, JSON.stringify({ ...puzzle, replay })]);
    added += result.rowCount;
  }
});
console.log(`Added ${added} puzzles (${catalog.length} in the catalog).`);
