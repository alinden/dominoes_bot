import { createHash } from 'node:crypto';
import { query, transaction } from '../lib/database.mjs';
import { displayRating, initialRating, updateRating, withInactivity } from '../lib/glicko.mjs';
import { puzzleResult } from '../lib/puzzle-result.mjs';

const puzzleId = /^[a-z0-9]{7}$/;
const credentialFormat = /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/i;
const validAction = (move) => Array.isArray(move) && move.length === 2 && move.every(Number.isInteger) &&
  ((move[0] >= 0 && move[0] < 28 && move[1] >= 0 && move[1] < 4) ||
    ((move[0] === -1 || move[0] === -2) && move[1] === -1));

async function loadPuzzle(sql, key, id, exclude) {
  const [players, puzzles] = await sql.transaction([
    sql`SELECT rating, deviation, volatility, last_attempt FROM puzzle_players WHERE credential_hash = ${key}`,
    sql`SELECT p.id, p.version, p.payload, p.rating, p.deviation,
           EXISTS (SELECT 1 FROM puzzle_attempts a WHERE a.credential_hash = ${key}
             AND a.puzzle_id = p.id AND a.puzzle_version = p.version) AS attempted
         FROM rated_puzzles p WHERE p.published
           AND (${id}::text IS NULL OR p.id = ${id})
           AND (${exclude}::text IS NULL OR p.id <> ${exclude})
           AND (${id}::text IS NOT NULL OR NOT EXISTS (
             SELECT 1 FROM puzzle_attempts a WHERE a.credential_hash = ${key}
               AND a.puzzle_id = p.id AND a.puzzle_version = p.version))
         ORDER BY p.version DESC, random() LIMIT 1`,
  ]);
  const puzzle = puzzles[0];
  return {
    player: displayRating(withInactivity(players[0] ?? initialRating, new Date())),
    puzzle: puzzle ? { ...puzzle.payload, id: puzzle.id, version: puzzle.version,
      rating: displayRating(puzzle), attempted: puzzle.attempted } : null,
  };
}

async function submitAttempt(transaction, key, id, version, actions) {
  return transaction(async (db) => {
    await db.query('INSERT INTO puzzle_players (credential_hash) VALUES ($1) ON CONFLICT DO NOTHING', [key]);
    const player = (await db.query(
      'SELECT * FROM puzzle_players WHERE credential_hash = $1 FOR UPDATE', [key])).rows[0];
    const puzzle = (await db.query(
      'SELECT * FROM rated_puzzles WHERE id = $1 AND version = $2 AND published FOR UPDATE', [id, version])).rows[0];
    if (!puzzle) return { error: 'Puzzle version unavailable.', status: 404 };
    const existing = (await db.query(
      'SELECT solved FROM puzzle_attempts WHERE credential_hash = $1 AND puzzle_id = $2 AND puzzle_version = $3',
      [key, id, version])).rows[0];
    const now = new Date();
    const activePlayer = withInactivity(player, now);
    if (existing) return { rated: false, solved: existing.solved, player: displayRating(activePlayer), puzzle: displayRating(puzzle) };
    const solved = puzzleResult(puzzle.payload.position, actions);
    if (solved === null) return { error: 'The attempt is incomplete or invalid.', status: 400 };
    const score = Number(solved);
    const newPlayer = updateRating(activePlayer, [{ opponent: puzzle, score }]);
    const newPuzzle = updateRating(puzzle, [{ opponent: activePlayer, score: 1 - score }]);
    await db.query('INSERT INTO puzzle_attempts (credential_hash, puzzle_id, puzzle_version, solved, actions) VALUES ($1,$2,$3,$4,$5)',
      [key, id, version, solved, JSON.stringify(actions)]);
    await db.query('UPDATE puzzle_players SET rating=$2, deviation=$3, volatility=$4, last_attempt=$5 WHERE credential_hash=$1',
      [key, newPlayer.rating, newPlayer.deviation, newPlayer.volatility, now]);
    await db.query('UPDATE rated_puzzles SET rating=$3, deviation=$4, volatility=$5 WHERE id=$1 AND version=$2',
      [id, version, newPuzzle.rating, newPuzzle.deviation, newPuzzle.volatility]);
    return { rated: true, solved, player: displayRating(newPlayer), puzzle: displayRating(newPuzzle) };
  });
}

export function createPuzzleHandler(database) {
  return async function handler(request) {
    const origin = request.headers.get('origin');
    const allowed = (process.env.PUZZLE_ORIGINS ?? 'https://bonefishdominoes.com').split(',').map((s) => s.trim());
    const headers = { 'Cache-Control': 'no-store', Vary: 'Origin' };
    if (origin && !allowed.includes(origin)) return Response.json({ error: 'Origin not allowed.' }, { status: 403, headers });
    if (origin) headers['Access-Control-Allow-Origin'] = origin;
    const reply = (body, status = 200) => Response.json(body, { status, headers });
    if (request.method !== 'POST') return reply({ error: 'Use POST.' }, 405);
    try {
      const text = await request.text();
      if (text.length > 8192) return reply({ error: 'Request too large.' }, 413);
      let body;
      try { body = JSON.parse(text); } catch { return reply({ error: 'Invalid JSON.' }, 400); }
      if (!body || typeof body.credential !== 'string' || !credentialFormat.test(body.credential)) {
        return reply({ error: 'Invalid guest credential.' }, 400);
      }
      const key = createHash('sha256').update(body.credential.toLowerCase()).digest('hex');
      if (body.type === 'load') {
        if ([body.id, body.exclude].some((id) => id != null && (typeof id !== 'string' || !puzzleId.test(id)))) {
          return reply({ error: 'Invalid puzzle ID.' }, 400);
        }
        return reply(await loadPuzzle(database.query(), key, body.id ?? null, body.exclude ?? null));
      }
      if (body.type === 'attempt' && typeof body.id === 'string' && puzzleId.test(body.id) &&
          Number.isInteger(body.version) && body.version > 0 && body.version <= 2147483647 &&
          Array.isArray(body.actions) && body.actions.length > 0 && body.actions.length <= 80 && body.actions.every(validAction)) {
        const outcome = await submitAttempt(database.transaction, key, body.id, body.version, body.actions);
        return reply(outcome, outcome.status);
      }
      return reply({ error: 'Invalid puzzle request.' }, 400);
    } catch (error) {
      // Avoid logging credentials, SQL payloads, or connection strings.
      console.error('Puzzle API:', error.code ?? error.name);
      return reply({ error: 'Rated puzzles are temporarily unavailable.' }, 503);
    }
  };
}

export default createPuzzleHandler({ query, transaction });
